;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

;;#+allegro
;;(setf (net.html.parser::tag-no-end :button) nil)

(defun crawl (&key
		part
		url-path ;; to give explicit url instead of part type. 
		(host "localhost") 
                (port *http-port*) 
                (output-root (make-pathname 
                              :directory (list :absolute "tmp" "sites"
					       (cond (part (format nil "~(~a~)" (read-from-string part)))
						     (url-path (format nil "~(~a~)"
								       (first
									(remove "" (glisp:split-regexp "/" url-path )
										:test #'string-equal))))
						     (t (error "Neither :part nor :url was specified to the crawl function.~%"))))))
                (visited-urls (make-hash-table :test #'equalp))
                make-part-args)
  
  "Void. Instantiates and \"Crawls\" a given object instance and creates static HTML pages reflecting 
the instance tree. This means it will recursively follow all the links for the object. By default 
the files are written into \"/tmp/sites/\".

:arguments (part \"String. Names a package-qualified part which should mix in `base-html-sheet`.\")
:&key ((host \"localhost\") \"String. Host on which the server is running.\"
       (port 9000) \"Integer. Port on which the server is running.\"
       (output-root \"/tmp/sites/[non-package-qualified-part-name]/\") \"String or pathname. Directory where filfes will be written\"
       make-part-args \"Plist. Other make-instance arguments to use to initialize the object.\")

:example 


```lisp
    (gwl:crawl \"yadd:assembly\")
```

"

  ;; the crawl's own /make request is for PART's type: it is let through
  ;; the /make door for the crawl (*make-door-types*), *developing?*
  ;; being off for it
  (let ((developing? *developing?*)
        (make-door-types *make-door-types*))
    (setq *developing?* nil)
    (unless url-path
      (let ((type (ignore-errors (read-safe-string part))))
        (when (and type (symbolp type))
          (setq *make-door-types* (cons type *make-door-types*)))))
  
    (let ((url (or url-path
		   (format nil "/make?part=~a~{~a~}" 
			   part
			   (mapcar #'(lambda(key val)
                                       (format nil "&~a=~a" key val))
				   (plist-keys make-part-args) (plist-values make-part-args))))))
      (crawl-url url host port output-root visited-urls))
  
    (setq *make-door-types* make-door-types)
    (setq *developing?* developing?)))


(defun crawl-anchor (anchor host port output-root visited-urls)
  (let ((uri (net.uri:parse-uri (getf (rest (first anchor)) :href))))
    (let ((scheme (net.uri:uri-scheme uri))
	  (uri-host (net.uri:uri-host uri))
	  (uri-port (net.uri:uri-port uri))
	  (path (net.uri:uri-path uri)))
      (unless (or (null path) ;; empty path - likely hash mark anchor.
                  (not (string-equal (pathname-type path) "html")) ;; punt on non-html urls
		  scheme uri-host uri-port ;; this is external - don't crawl.
		  (gethash path visited-urls)) ;; already crawled - don't crawl
	(crawl-url path host port output-root visited-urls)))))

    
(defun crawl-url (url host port output-root visited-urls)
  (setf (gethash url visited-urls) t)
  (multiple-value-bind (html code headers uri)
      (net.aserve.client:do-http-request (format nil "http://~a:~a~a" host port url))
      (declare (ignore code headers))
      (let* ((lhtmls (net.html.parser:parse-html
		      html
		      :callbacks (list (cons :a #'(lambda(anchor)
						    (crawl-anchor anchor host port
								  output-root visited-urls))))))
	     (lhtml1 (first lhtmls))
	     (lhtml2 (second lhtmls))
	     (lhtml (if (eql (first lhtml1) :!doctype) lhtml2 lhtml1))
             (uri-path (net.uri:uri-path uri))
             (output-path 
              (let* ((components (let ((components (remove "" (glisp:split-regexp "/" uri-path) :test #'string-equal)))
				   (if (find "sessions" components :test #'string-equal) (rest (rest components)) components)))
                     (directory (butlast components)))
		(destructuring-bind (name &optional type) (glisp:split-regexp "\\." (lastcar components))
                  (make-pathname :directory (append (pathname-directory output-root) directory) :name name :type type)))))

        (let ((lhtml (relativize-lhtml lhtml uri-path output-path host port visited-urls)))
          (ensure-directories-exist (directory-namestring output-path))
          (with-open-file (out output-path :direction :output :if-exists :supersede :if-does-not-exist :create)
            (html-print lhtml out))))))

(defun relativize-lhtml (lhtml url output-path host port visited-urls)
  (when (and lhtml url (not (string-equal url "#"))
	     (not (eql lhtml :unknown)) (not (eql url :unknown)))
    (mapcar #'(lambda(element)
		(let ((link-tag (when (and (consp element)(oddp (length element)))
				  (cond ((getf (rest element) :src) :src)
					((getf (rest element) :href) :href)))))
				      
                  (cond ((atom element) element)
			((and (eql (first element) :a)
			      (let* ((uri (let ((url-string (getf (rest element) :href)))
					    (unless url-string (error ":a tag without :href found in ~s" lhtml))
					    (net.uri:parse-uri url-string)))
				     (uri-host (net.uri:uri-host uri))
				     (uri-scheme (net.uri:uri-scheme uri))
				     (uri-port (net.uri:uri-port uri))
				     (uri-path (net.uri:uri-path uri))
				     (components (remove "" (glisp:split-regexp "/" uri-path) :test #'string-equal))
				     (components (if (find "sessions" components :test #'string-equal)
						     (rest (rest components)) components)))

				(and (consp components) (null uri-host) (null uri-scheme) (null uri-port)
				     (destructuring-bind (name &optional type) (glisp:split-regexp "\\." (lastcar components))
				       (declare (ignore name))
				       (member type '("htm" "html") :test #'string-equal)))))

			 
			 (let ((element (copy-list element)))
                           (setf (getf (rest element) :href) (relativize-url (getf (rest element) :href) url))

                           element))

			((eql (first element) :a) element)

			((and (or (and link-tag (member (first element) '(:img :link)))
				  (and (eql (first element) :input)
				       (string-equal (format nil "~(~a~)"
							     (getf (rest element) :type)) "image")))
                       
			      (let* ((uri (let ((url-string (getf (rest element) link-tag))) ;; "(\\.\\./)+" "/\\&"
					    (unless url-string (error "~a tag without :href found in ~s" link-tag lhtml))
					    (net.uri:parse-uri url-string)))
				     (uri-host (net.uri:uri-host uri))
				     (uri-scheme (net.uri:uri-scheme uri))
				     (uri-port (net.uri:uri-port uri)))
				(and (null uri-host) (null uri-scheme) (null uri-port))))

			 (let* ((element (copy-list element))
				(link-path (setf (getf (rest element) link-tag)
						 (relativize-url (getf (rest element) link-tag) url))))

			   (let ((link-output (merge-pathnames link-path output-path))
				 (link-url (format nil "http://~a:~a/~a" host port
						   (glisp:replace-regexp  link-path "\\.\\./" ""))))


			     (unless (gethash link-url visited-urls)
			       (ensure-directories-exist link-output)
			       (with-open-file (out link-output :direction :output
						    :element-type '(unsigned-byte 8)
						    :if-exists :supersede :if-does-not-exist :create)
				 (write-sequence (net.aserve.client:do-http-request link-url :format :binary) out))
			       (setf (gethash link-url visited-urls) t)))
			 
			   element))
			
			((or (member (first element) '(:img :link))
			     (and (eql (first element) :input)
				  (string-equal (format nil "~(~a~)"
							(getf (rest element) :type)) "image"))) element)
		      
			(t (relativize-lhtml element url output-path host port visited-urls)))))
            lhtml)))


(defun relativize-url (url base)

  (if (string-equal (subseq url 0 2) "..") url
      (let ((url-list (split url #\/))
            (base-list (split base #\/)))
	(let ((index 0) done?)
	  (mapc #'(lambda(url-component base-component)
                    (if (and (not done?)
                             (string-equal url-component base-component))
			(incf index) 
			(setq done? t)))
		url-list base-list)
        
	  (when (and (eql index (length url-list))
                     (eql (length url-list) (length base-list))
                     (string-equal (lastcar url-list) (lastcar base-list)))
            (decf index))
        
	  (setq url-list (subseq url-list index)
		base-list (subseq base-list index))
        
	  (let ((parent-levels (if (null base-list) 0
				   (- (length base-list)
                                      (if (search "." (lastcar base-list)) 1 0)))))
            (format nil "~{~a~}~{~a~^/~}" 
                    (make-list parent-levels :initial-element "../")
                    url-list))))))


#+nil
(defun relativize-image-source (url base)
  (let ((length (- (length (split base #\/)) 3)))
    (cond ((> length 0)
           (format nil "~{~a~^/~}~a"
                   (make-list length :initial-element "..")
                   url))
          ((and (zerop length) (eql (aref url 0) #\/))
           (subseq url 1))
          (t url))))


    

(defun copy-url (url dest)
  (with-open-file (out dest :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (write-sequence (net.aserve.client:do-http-request url :format :binary) out)))


;;
;; Mirroring a static site
;;
;; CRAWL above renders a GWL application's own pages into static files,
;; re-printing each page.  MIRROR-SITE keeps a byte-for-byte copy of a
;; static site that someone else serves: a backup kept quietly against
;; the day the site is unreachable.  It is meant to be run on a
;; schedule, so it is polite and incremental:
;;
;;  - one request at a time, DELAY seconds apart, saying who it is in
;;    its User-Agent, and honoring the site's robots.txt;
;;  - each later run asks with the ETag and Last-Modified of the last
;;    one, so a page that has not changed costs a 304 and no body;
;;  - a page is written only when the site answers 200 with a body.  An
;;    error, a timeout or a site that is down never deletes or
;;    overwrites what the mirror holds, and a run whose first request
;;    fails changes nothing at all.
;;
;; Pages are found from the root, the site's sitemap, EXTRA-PATHS (files
;; a script loads that no page links to), and the href, src and CSS
;; url() references of every HTML, XML and CSS file, kept to the root's
;; scheme, host, port and directory.  Addresses with a query string are
;; not followed.  What each address answered is kept in
;; .mirror-manifest.sexp at the top of the copy.
;;

(defparameter *mirror-user-agent* "clnet-mirror/1.0 (+https://common-lisp.net/)"
  "String.  The User-Agent mirror-site sends.")

(defun mirror-site (root-url output-root &key (delay 2) (max-requests 5000)
                                              extra-paths (verbose t))
  "Plist.  Copies the static site at ROOT-URL into OUTPUT-ROOT, or
refreshes a copy already there, and returns a summary: :requests made,
:fetched (written), :unchanged (304), :failed (a list of the address
and what it answered), :aborted (a reason, when the run stopped early)
and :files (the number of addresses the manifest holds).

:arguments (root-url \"String.  The site's address, ending in / for a directory.\"
            output-root \"Pathname or string.  Directory holding the copy.\")
:&key ((delay 2) \"Number.  Seconds to wait before every request but the first.\"
       (max-requests 5000) \"Integer.  The most requests one run makes.\"
       (extra-paths nil) \"List of strings.  Paths, relative to the root, to fetch
                          although no page links to them.\"
       (verbose t) \"Boolean.  Print a line for each page fetched or failed.\")

:example
```lisp
    (gwl:mirror-site \"https://metaspec.dev/\" \"/srv/mirror/metaspec.dev/\"
                     :extra-paths (list \"search-index.json\" \"robots.txt\" \"sitemap.xml\"))
```"
  (let* ((root (net.uri:parse-uri root-url))
         (scheme (string-downcase (string (net.uri:uri-scheme root))))
         (host (net.uri:uri-host root))
         (port (net.uri:uri-port root))
         (base (let ((path (or (net.uri:uri-path root) "/")))
                 (subseq path 0 (1+ (position #\/ path :from-end t)))))
         (output-root (uiop:ensure-directory-pathname output-root))
         (manifest-file (merge-pathnames ".mirror-manifest.sexp" output-root))
         (manifest (mirror-read-manifest manifest-file))
         (queue nil) (seen (make-hash-table :test #'equal))
         (requests 0) (fetched 0) (unchanged 0) (failed nil) (aborted nil)
         (failures-in-a-row 0) (disallowed nil))
    (labels ((address (path)
               (format nil "~a://~a~@[:~a~]~a" scheme host port path))
             (in-scope (path)
               (and (stringp path)
                    (eql 0 (search base path))
                    (notany #'(lambda (prefix) (eql 0 (search prefix path))) disallowed)))
             (enqueue (path)
               (when (and (in-scope path) (not (gethash path seen)))
                 (setf (gethash path seen) t)
                 (setq queue (nconc queue (list path)))))
             (enqueue-references (text page-path)
               (dolist (reference (mirror-references text))
                 (enqueue (mirror-resolve reference page-path scheme host port))))
             (fetch (path)
               ;; Values: the body's octets or NIL, and the status (an
               ;; integer, or the condition signalled).
               (when (plusp requests) (sleep delay))
               (incf requests)
               (let* ((known (and (probe-file (mirror-local-file output-root path))
                                  (gethash path manifest)))
                      (headers (append (list (cons "User-Agent" *mirror-user-agent*))
                                       (when (getf known :etag)
                                         (list (cons "If-None-Match" (getf known :etag))))
                                       (when (getf known :last-modified)
                                         (list (cons "If-Modified-Since" (getf known :last-modified)))))))
                 (handler-case
                     (multiple-value-bind (body status response-headers)
                         (glisp:http-request (address path) :binary? t :headers headers)
                       (flet ((header (name) (cdr (assoc name response-headers :test #'string=))))
                         (case status
                           (200 (let ((file (mirror-local-file output-root path)))
                                  (ensure-directories-exist file)
                                  (with-open-file (out file :direction :output
                                                            :element-type '(unsigned-byte 8)
                                                            :if-exists :supersede
                                                            :if-does-not-exist :create)
                                    (write-sequence body out))
                                  (setf (gethash path manifest)
                                        (list :status 200 :etag (header "etag")
                                              :last-modified (header "last-modified")
                                              :content-type (header "content-type")
                                              :length (length body) :checked (get-universal-time)))
                                  (incf fetched)
                                  (when verbose (format t "~&mirror: ~a (~d bytes)~%" path (length body)))
                                  (values body 200)))
                           (304 (setf (getf (gethash path manifest) :checked) (get-universal-time))
                                (incf unchanged)
                                (values (mirror-file-octets (mirror-local-file output-root path)) 304))
                           (t (values nil status)))))
                   (error (condition) (values nil condition)))))
             (text-of (path octets)
               ;; Only HTML, XML and CSS are read for references; the
               ;; references are ASCII, so a Latin-1 reading finds them.
               (let ((type (or (getf (gethash path manifest) :content-type) "")))
                 (when (and octets (or (search "html" type) (search "xml" type) (search "css" type)))
                   (map 'string #'code-char octets)))))
      ;; robots.txt first: it says what to leave alone and where the
      ;; sitemap is.  The first request is also the check that the site
      ;; is there at all.
      (multiple-value-bind (robots status) (fetch (concatenate 'string base "robots.txt"))
        (cond ((and (integerp status) (member status '(200 304)))
               (multiple-value-bind (disallow sitemaps)
                   (mirror-parse-robots (map 'string #'code-char robots))
                 (setq disallowed disallow)
                 (dolist (sitemap sitemaps)
                   (enqueue (mirror-resolve sitemap base scheme host port)))))
              ((and (integerp status) (< status 500))) ; no robots.txt: nothing disallowed
              (t (setq aborted (format nil "robots.txt: ~a" status)))))
      (unless aborted
        (setf (gethash (concatenate 'string base "robots.txt") seen) t)
        (enqueue base)
        (enqueue (concatenate 'string base "sitemap.xml"))
        (dolist (path extra-paths) (enqueue (concatenate 'string base path)))
        (loop while (and queue (not aborted))
              do (let ((path (pop queue)))
                   (if (>= requests max-requests)
                       (setq aborted (format nil "max-requests (~d) reached" max-requests))
                       (multiple-value-bind (octets status) (fetch path)
                         (cond ((and (integerp status) (member status '(200 304)))
                                (setq failures-in-a-row 0)
                                (let ((text (text-of path octets)))
                                  (when text (enqueue-references text path))))
                               (t (push (list path (if (integerp status) status (princ-to-string status)))
                                        failed)
                                  (when verbose (format t "~&mirror: ~a FAILED ~a~%" path status))
                                  ;; A 404 is the page's trouble; a refused
                                  ;; connection or a 5xx is the site's.
                                  (if (and (integerp status) (< status 500))
                                      (setq failures-in-a-row 0)
                                      (when (>= (incf failures-in-a-row) 10)
                                        (setq aborted "ten requests in a row failed: the site looks down")))))))))
        (mirror-write-manifest manifest-file manifest))
      (list :requests requests :fetched fetched :unchanged unchanged
            :failed (nreverse failed) :aborted aborted
            :files (hash-table-count manifest)))))

(defun mirror-references (text)
  "List of strings.  The href=, src=, CSS url() and sitemap <loc>
references in TEXT, whole addresses and relative ones alike."
  (let (references)
    (dolist (opener '("href=" "src=" "url(" "<loc>") (nreverse references))
      (let ((start 0))
        (loop for at = (search opener text :start2 start :test #'char-equal)
              while at
              do (let* ((from (+ at (length opener)))
                        (quote-char (and (< from (length text)) (find (char text from) "\"'")))
                        (from (if quote-char (1+ from) from))
                        (end (position-if #'(lambda (c)
                                              (if quote-char
                                                  (char= c quote-char)
                                                  (find c " )<>\"'
	")))
                                          text :start from)))
                   (when (and end (> end from))
                     (push (subseq text from end) references))
                   (setq start (or end from))))))))

(defun mirror-resolve (reference page-path scheme host port)
  "String or NIL.  The path REFERENCE names, read relative to the page
at PAGE-PATH, when it is on the same scheme, host and port and carries
no query; the fragment is dropped."
  (let ((uri (ignore-errors
              (net.uri:merge-uris (net.uri:parse-uri reference)
                                  (net.uri:parse-uri
                                   (format nil "~a://~a~@[:~a~]~a" scheme host port page-path))))))
    (when (and uri
               (string-equal scheme (string (net.uri:uri-scheme uri)))
               (string-equal host (net.uri:uri-host uri))
               (eql port (net.uri:uri-port uri))
               (null (net.uri:uri-query uri)))
      (or (net.uri:uri-path uri) "/"))))

(defun mirror-parse-robots (text)
  "Two values: the Disallow prefixes that apply to every agent (User-agent
*), and the Sitemap addresses."
  (let (disallow sitemaps applies?)
    (dolist (line (glisp:split-regexp "[\\r\\n]+" text))
      (let* ((line (string-trim " 	" (subseq line 0 (or (position #\# line) (length line)))))
             (colon (position #\: line))
             (field (and colon (string-trim " 	" (subseq line 0 colon))))
             (value (and colon (string-trim " 	" (subseq line (1+ colon))))))
        (cond ((null field))
              ((string-equal field "user-agent") (setq applies? (string= value "*")))
              ((and applies? (string-equal field "disallow") (plusp (length value)))
               (push value disallow))
              ((string-equal field "sitemap") (push value sitemaps)))))
    (values (nreverse disallow) (nreverse sitemaps))))

(defun mirror-local-file (output-root path)
  "Pathname.  Where the copy under OUTPUT-ROOT keeps the page at PATH: a
directory's page as index.html.  A path climbing out of the copy is an
error."
  (let* ((components (remove "" (glisp:split-regexp "/" path) :test #'string=))
         (directory? (or (null components) (char= (char path (1- (length path))) #\/)))
         (directories (if directory? components (butlast components)))
         (leaf (if directory? "index.html" (car (last components))))
         (dot (position #\. leaf :from-end t)))
    (when (some #'(lambda (part) (member part '("." "..") :test #'string=)) components)
      (error "mirror: refusing the path ~s, which climbs out of the copy." path))
    (make-pathname :directory (append (pathname-directory output-root) directories)
                   :name (if (and dot (plusp dot)) (subseq leaf 0 dot) leaf)
                   :type (if (and dot (plusp dot)) (subseq leaf (1+ dot)) nil)
                   :defaults output-root)))

(defun mirror-file-octets (file)
  "Octet vector or NIL.  The contents of FILE, when it exists."
  (when (probe-file file)
    (with-open-file (in file :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        octets))))

(defun mirror-read-manifest (file)
  "Hash table.  The manifest of an earlier run, from FILE, or an empty one."
  (let ((table (make-hash-table :test #'equal)))
    (when (probe-file file)
      (with-open-file (in file)
        (with-standard-io-syntax
          (let ((*read-eval* nil))
            (dolist (entry (read in nil nil))
              (setf (gethash (first entry) table) (rest entry)))))))
    table))

(defun mirror-write-manifest (file table)
  "Writes TABLE to FILE, sorted by path, readable by mirror-read-manifest."
  (ensure-directories-exist file)
  (let (entries)
    (maphash #'(lambda (path plist) (push (cons path plist) entries)) table)
    (with-open-file (out file :direction :output :if-exists :supersede :if-does-not-exist :create)
      (with-standard-io-syntax
        (let ((*print-readably* t) (*print-pretty* t))
          (format out ";; mirror-site manifest: path, then what the site last answered.~%")
          (prin1 (sort entries #'string< :key #'first) out)
          (terpri out))))))

