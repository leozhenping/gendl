;;;;  -*- Coding: utf-8-unix -*-
;; Copyright 2002, 2012 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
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

(in-package :gwl-lift-tests)



(defparameter *locale-hash*
  (let ((strings 
	  `(:hey-now
	    (:english "Hey Now"
	     :chinese "嘿，现在"))))
    (let ((ht (make-hash-table :size (length strings))))
      (mapc #'(lambda(key value) (setf (gethash key ht) value))
	    (plist-keys strings) (plist-values strings)) ht)))


(defun locale-string (key)
  (gethash key *locale-hash*))

;;
;; Expected wire representation of the three-character Chinese menu
;; label used in language-choice's :choice-plist below.
;;
;; Expressed as OCTETS rather than as a string literal on purpose: the
;; assertion must not depend on this file's own source encoding, on the
;; external-format used to compile it, or on the re-encoding risk in
;; docker/build-build/pipeline-tests.lisp (which copies regression/ into
;; ~/tmp/regression/ before loading it).  The label itself stays a
;; literal down in the :choice-plist -- carrying a source literal
;; through to the wire intact is precisely what is under test.
;;
;;   U+4E2D U+56FD U+7684  ==>  E4 B8 AD  E5 9B BD  E7 9A 84
;;
(defparameter *chinese-label-utf-8-octets*
  (coerce '(#xE4 #xB8 #xAD #xE5 #x9B #xBD #xE7 #x9A #x84) 'vector))

;;
;; What a doubly-encoded (mojibake) page carries instead: each of the
;; nine octets above re-encoded as UTF-8 in its own right.  Testing for
;; this explicitly turns a bare "not found" into a named diagnosis.
;;
(defparameter *chinese-label-double-encoded-octets*
  (coerce '(#xC3 #xA4 #xC2 #xB8 #xC2 #xAD
            #xC3 #xA5 #xC2 #x9B #xC2 #xBD
            #xC3 #xA7 #xC2 #x9A #xC2 #x84)
          'vector))

(defun ascii-octets (string)
  "STRING, which must be pure ASCII, as a vector of octets."
  (map 'vector #'char-code string))

(define-object hey-now (base-ajax-sheet)
  
  :input-slots ((language-default :english))

  :computed-slots
  ((title "Hey Now")
   (lang (the language-choice value))

   (html-sections (list (the main-section)))

   (main-sheet-body (with-cl-who-string ()
		      (str (the main-section main-div))))


   (instance-id "hey-now")


   ;;
   ;; --- UTF-8 round trip -------------------------------------------
   ;;
   ;; One fetch, taken as raw octets.
   ;;
   ;; We deliberately do NOT let the aserve client decode for us.
   ;; read-response-body decodes with
   ;;
   ;;   (stream-external-format (client-request-socket creq))
   ;;
   ;; -- the SOCKET's external format, not the :external-format
   ;; argument handed to do-http-request.  On non-Allegro Lisps
   ;; make-http-client-request never sets the socket's external format
   ;; (upstream, the stanza that would is guarded
   ;; #+(and allegro (version>= 6 0))), so a decoded body follows the
   ;; ambient default of the image.  The previous version of this test
   ;; searched a DECODED body for a literal, and so passed or failed on
   ;; the container's locale rather than on anything about Gendl.
   ;;
   ;; Asserting on octets is also strictly stronger.  The old test
   ;; passed whenever the server's encoding and the client's decoding
   ;; merely AGREED -- including when both were wrong -- so a
   ;; doubly-encoded page could never have been caught.
   ;;
   (response (the (fetch-page)))
   (response-octets  (first  (the response)))
   (response-status  (second (the response)))
   (response-headers (third  (the response)))

   (page-is-hey-now?
    (when (search (ascii-octets "Hey Now") (the response-octets)) t))

   (status-ok? (eql (the response-status) 200))

   (utf-8-label-present?
    (when (search *chinese-label-utf-8-octets* (the response-octets)) t))

   (single-encoded?
    (not (search *chinese-label-double-encoded-octets* (the response-octets))))

   (charset-declared-utf-8?
    (let ((content-type (cdr (assoc :content-type (the response-headers)))))
      (when (and content-type
                 (search "utf-8" content-type :test #'char-equal))
        t)))

   ;;
   ;; Reported as keywords rather than T/NIL so a failure names the
   ;; aspect that broke, and so gdl-lift-utils::flatten cannot swallow a
   ;; NIL and reduce a clear mismatch to a length discrepancy.
   ;;
   (regression-test-data
    (list (if (the page-is-hey-now?)        :page-ok        :page-wrong)
          (if (the status-ok?)              :status-200     :status-not-200)
          (if (the utf-8-label-present?)    :utf-8-present  :utf-8-missing)
          (if (the single-encoded?)         :single-encoded :double-encoded)
          (if (the charset-declared-utf-8?) :charset-utf-8  :charset-undeclared))))

  :objects
  ((main-section :type 'sheet-section
                 :dom-id "main-section"
		 :inner-html (with-cl-who-string ()
			       (:p (str (the development-links)))
			       (:p (:h1 (str (getf (locale-string :hey-now) :english))))
			       (:p (:fieldset (str (the language-choice html-string))))))

   (language-choice :type 'menu-form-control
                    :id "language-choice"
		    :size 1
		    :prompt "Choose Language"
		    :ajax-submit-on-change? t
		    :default (the language-default)
		    :choice-plist (list :english "English" :chinese "中国的")))

  :functions
  (;;
   ;; I/O belongs in :functions, not in the demand chain.
   ;;
   ;; Note what is absent: the two (gwl:start-gwl) calls the previous
   ;; version of this test made from inside regression-test-data.
   ;; Starting a listener as a side effect of asking an object for a
   ;; value is not sanctioned GDL, and it is what produced the stray
   ;;
   ;;   Trying to start AllegroServe on 9080...
   ;;
   ;; lines in the middle of test runs.  The server is already up by the
   ;; time the tests run: docker/build-build/pipeline-tests.lisp calls
   ;; (gdl:start-gdl!) at toplevel, and the (with-all-servers ...)
   ;; publish at the bottom of this file already presupposes it.
   ;;
   ;; The duplicated second request is gone as well -- nothing in the
   ;; assertion ever needed it.
   ;;
   (fetch-page
    ()
    (multiple-value-bind (body status headers)
        (net.aserve.client:do-http-request
            (format nil "http://127.0.0.1:~a/hey-now"
                    (gwl::server-port :server *http-server*))
          :format :binary)
      (list body status headers)))))

;;(publish-gwl-app "/hey-now" 'hey-now)

(with-all-servers
    (server)
  (publish-shared  'hey-now  :server server :path "/hey-now"))


(register-test-definition 'hey-now)



