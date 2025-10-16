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
       ;; Only define once
       (when (not (ps:aref window "GWL_CALL_KV"))

         ;; Serialize [ [":k1", v1], [":k2", v2], ... ] -> "(:k1 v1 :k2 v2)"
         ;; Enhanced to handle arrays and objects properly
         (defun __gwl_kw_pairs_to_lisp (pairs)
           (ps:var s "(")
           (ps:var n (if (ps:getprop pairs "length") (ps:getprop pairs "length") 0))
           (dotimes (i n)
             (ps:var kv (ps:aref pairs i))
             (when (and kv (>= (ps:getprop kv "length") 2))
               (ps:var k (ps:aref kv 0))
               (ps:var v (ps:aref kv 1))
               (setf s (+ s " " k " "
                          (cond
                            ;; Handle null values
                            ((eql v null)
                             "nil")
                            ;; Handle numbers
                            ((eql (typeof v) "number")
                             ((ps:getprop v "toString")))
                            ;; Handle booleans
                            ((eql (typeof v) "boolean")
                             (if v "t" "nil"))
                            ;; Handle arrays - serialize as JSON with type prefix
                            (((ps:getprop *array "isArray") v)
                             (+ "\"__JS_ARRAY__" ((ps:getprop *j-s-o-n "stringify") v) "\""))
                            ;; Handle objects - serialize as JSON with type prefix
                            ((and (eql (typeof v) "object") v (not (eql v null)))
                             (+ "\"__JS_OBJECT__" ((ps:getprop *j-s-o-n "stringify") v) "\""))
                            ;; Handle strings and everything else
                            (t
                             (+ "\"" ((ps:getprop v "toString")) "\"")))))))
           (setf s (+ s ")"))  s)

         ;; Deserialize strings back to JavaScript objects/arrays if they have type prefixes
         (defun __gwl_parse_value (str)
           (cond
             ;; Handle JavaScript arrays
             ((and (eql (typeof str) "string")
                   (eql ((ps:getprop str "indexOf") "__JS_ARRAY__") 0))
              (let ((json-str ((ps:getprop str "substring") 12))) ; Remove "__JS_ARRAY__" prefix
                ((ps:getprop *j-s-o-n "parse") json-str)))
             ;; Handle JavaScript objects
             ((and (eql (typeof str) "string")
                   (eql ((ps:getprop str "indexOf") "__JS_OBJECT__") 0))
              (let ((json-str ((ps:getprop str "substring") 13))) ; Remove "__JS_OBJECT__" prefix
                ((ps:getprop *j-s-o-n "parse") json-str)))
             ;; Return as-is for everything else
             (t str)))

         (defun GWL_CALL_KV (iid bashee-rp respondent-rp &optional fn arguments quiet?)
           (ps:var pairs (if arguments arguments (array)))
           (ps:var args  (__gwl_kw_pairs_to_lisp pairs))
	   (ps:var func (or fn "()"))
           (ps:var resp  (if respondent-rp
                             (+ " :|respondent| (:%rp% " respondent-rp ")")
                             ""))
           (ps:var lisp (+ "(:|iid| \"" iid "\""
                           " :|bashee| (:%rp% " bashee-rp ")"
                           resp
                           " :|function| " func 
                           " :|arguments| " args ")"))

           ;; Prefer encode64 (Gendl), else btoa; then post via gdlAjax
           (ps:var enc  (or (ps:aref window "encode64") (ps:aref window "btoa")))
           (ps:var ajax (ps:aref window "gdlAjax"))

           (if (and enc ajax)
               (ps:chain window
                         ("gdlAjax" null (+ "args=" (enc lisp)) true quiet?))
               (ps:chain console (warn "[gwl] gdlAjax/encode64 missing — not posting"))))

         (setf (ps:aref window "GWL_CALL_KV") GWL_CALL_KV)
         (setf (ps:aref window "__gwl_parse_value") __gwl_parse_value)
         )))))

