;;
;; Patch to allegroserve to make file uploads work in non-allegro
;;
;;
;; FLAG -- get this merged into our zaserve 
;;
#-allegro
(in-package :net.aserve)

#-allegro
(defmethod get-multipart-sequence ((req http-request)
				   buffer
				   &key (start 0)
				     (end (length buffer))
				     (external-format 
				      *default-aserve-external-format* 
				      ef-spec))
  ;; fill the buffer with the chunk of data.
  ;; start at 'start' and go no farther than (1- end) in the buffer
  ;; return the index of the first character not placed in the buffer.
  
  
  ;; Since external-format not used in all versions
  (declare (ignorable external-format ef-spec))


  (let* ((mp-info (getf (request-reply-plist req) 'mp-info))
	 mpbuffer 
	 cur
	 pos
	 kind
	 text-mode
	 after)

    
    (typecase buffer
      ((array (unsigned-byte 8) (*))
       )
      ((array character (*))
       (setq text-mode t))
      (t 
       (error 
	"This function only accepts (array (unsigned-byte 8)) or character arrays")))
    (if* (null mp-info)
       then (error "get-multipart-sequence called before get-multipart-header"))
    
    (setq mpbuffer (mp-info-buffer mp-info)
	  cur      (mp-info-cur mp-info))

    (loop
      (case (mp-info-state mp-info)
	((:header :boundary :last-boundary)
                                        ; no data left
	 (return-from get-multipart-sequence nil))
	(:start
	 (error "get-multipart-sequence called before get-multipart-header"))
	((:body :partial)
	 (if* (eq (mp-info-state mp-info) :partial)
	    then      ; this was set below. we will return the partial
                                        ; at then end of the buffer
		      (setf (mp-info-state mp-info) :body)
		      (setq pos (mp-info-end mp-info))
	    else (multiple-value-setq (pos kind after) (scan-forward mp-info))
		 (setf (mp-info-after mp-info) after)
		 (setq cur (mp-info-cur mp-info)) ; scan-forward can change
		 )
	 
	 (if* (> pos cur)
	    then                        ; got something to return
		 (let* ((tocopy (min (- end start) (- pos cur)))
			(items tocopy))

                   
		   (if* text-mode
		      then
			  (dotimes (i tocopy)
			    (setf (aref buffer (+ start i))
			          (code-char (aref mpbuffer (+ cur i)))))
		      else 
			   (dotimes (i tocopy)
			     (setf (aref buffer (+ start i))
			           (aref mpbuffer (+ cur i)))))

                   
		   (if* (zerop items)
		      then         ; didn't find enough bytes to make 
                                        ; a character
			           (if* (null (shift-buffer-up-and-read mp-info))
			              then ; no more bytes available
				           (return-from get-multipart-sequence nil))
                                        ; loop around
		      else (setf (mp-info-cur mp-info) (+ cur tocopy))
			   (return-from get-multipart-sequence 
			     (+ start items))))
	  elseif (eq kind :partial)
	    then                       ; may be a boundary, can't tell
		  (if* (null (shift-buffer-up-and-read mp-info))
		     then     ; no more data, partial will never match
                                        ; so return the partial, this special
                                        ; state is recognized in this routine
			      (setf (mp-info-state mp-info) :partial)
                                        ; loop around
			      )
	  elseif (or (eq kind :boundary)
		     (eq kind :last-boundary))
	    then              ; hit a boundary, nothing more to return
		 (setf (mp-info-state mp-info) kind
		       (mp-info-cur   mp-info) pos)
		 (return-from get-multipart-sequence nil)))))))


;;; ------------------------------------------------------------------
;;; Client-side Host header patch [gornskew 2026-07-20]
;;;
;;; Stock make-http-client-request always emits its own Host header,
;;; so a caller-supplied Host in :headers yields TWO Host lines on the
;;; wire (RFC 7230 5.4 violation; breaks vhost-targeted requests, e.g.
;;; per-vhost do-http-request testing against localhost).  This copy
;;; skips the automatic Host emission when the caller supplied one.
;;; The one-line semantic change is marked "[gornskew patch 2026-07-20]"
;;; inline below; everything else is verbatim from client.cl.
;;;
;;; FLAG -- purge this defun once the fix trickles through the
;;; ecosystem: (a) Franz accepts it upstream in allegroserve, and
;;; (b) we merge it into zaserve (sources for reference:
;;; /projects/github/gendl/aserve/, zacl:
;;; /projects/gitlab.clnet/dcooper/zacl/).  Upstream submission notes:
;;; tmp/aserve-host-patch-upstream.md in this repository.
;;; Gated #-allegro (same policy as the multipart patch above): on
;;; Franz images we run their supported aserve unmodified and await
;;; the upstream fix; Cyclops-side Host normalization copes meanwhile.
;;; ------------------------------------------------------------------

#-allegro
(in-package :net.aserve.client)

#-allegro
(defun make-http-client-request (uri &rest args
				 &key 
				 (method  :get)  ; :get, :post, ....
				 (protocol  :http/1.1)
				 keep-alive 
				 (accept "*/*") 
				 cookies  ; nil or a cookie-jar
				 basic-authorization
				 digest-authorization
				 compress
				 content
				 content-length 
				 content-type
				 query
				 headers
				 proxy
				 proxy-basic-authorization
				 no-proxy
				 user-agent
				 (external-format 
				  *default-aserve-external-format*)
				 ssl
				 ssl-args
				 ssl-method
				 timeout
				 certificate
				 key
				 certificate-password
				 ca-file
				 ca-directory
                                 crl-file
                                 crl-check
				 verify
				 max-depth
				 connection
				 use-socket
                                 cache  ;; client-cache object
				     
				 )
  
  ;; 	        scheme  proxy  ssl    do
  ;;            ------  -----  ---    --
  ;;		http    nil    nil    http
  ;;		http    nil    t      ssl
  ;;		https   nil    any    ssl
  ;;		http    nonnil any    http to proxy 
  ;;		https   nonnil any    connect and https through tunnel
  ;;
  ;; (note if proxy given but host is on the no-proxy list then
  ;;  proxy is set to nil for this call)
  ;;

  (declare (ignorable timeout certificate key certificate-password ca-file 
		      ca-directory crl-file crl-check verify max-depth 
                      ssl-method ssl-args))
  
  
  (if* (and connection (not use-socket))
     then ; try using it
	  (handler-case (return-from make-http-client-request
			  (apply #'make-http-client-request 
				 uri
				 :use-socket connection
				 args))
	    (error (c)
	      (declare (ignore c))
	      (ignore-errors (close connection))
              ; drop into code to do it normally
	      )))
  
  (if* (and (not use-socket)
            proxy)
     then (multiple-value-setq (use-socket proxy)
            (apply #'maybe-setup-proxy-tunnel uri args)))
                                      
            
          
  (let (host sock port fresh-uri scheme-default-port cookie-string cacheable)
    ;; start a request
    (with-stream-closed-on-failure (sock)
      ;; CONNECT method requests do not require a uri
      ;; but do require a proxy host:port.
      (if* (eq method :connect)
         then (if* (not proxy)
                 then (error "A proxy argument must be supplied when making a connect request."))
         else ; parse the uri we're accessing
              (if* (not (typep uri 'net.uri:uri))
                 then (setq uri (net.uri:parse-uri uri)
                            fresh-uri t))
      
              ; make sure it's an http uri
              (case (or (net.uri:uri-scheme uri) :http)
                (:http nil)
                (:https (setq ssl t))
                (t (error "Can only do client access of http or https uri's, not ~s" uri)))
    
              ; make sure that there's a host
              (if* (null (setq host (net.uri:uri-host uri)))
                 then (error "need a host in the client request: ~s" uri))
  
              (setq scheme-default-port
                (case (or (net.uri:uri-scheme uri) (if* ssl 
                                                      then :https
                                                      else :http))
                  (:http 80)
                  (:https 443)))
      
              ; default the port to what's appropriate for http or https
              (setq port (or (net.uri:uri-port uri) scheme-default-port)))
      
      (if* proxy
	 then ; see if the no-proxy list disables
              ; the proxy for this call
	      (if* (and no-proxy (atom no-proxy))
		 then ; in case just a single string given
		      (setq no-proxy (list no-proxy)))
	      
              (setq proxy (process-no-proxy host proxy no-proxy)))
				  
	      
      (if* proxy
         then ; sent request through a proxy server
              (assert (stringp proxy) (proxy) 
                "proxy value ~s should be a string" proxy)
              (multiple-value-bind (phost pport)
                  (net.aserve::get-host-port proxy)
                (if* (null phost)
                   then (error "proxy arg should have form \"foo.com\" ~
  or \"foo.com:8000\", not ~s" proxy))
                
                (setq sock 
                  (or use-socket
                      (with-socket-connect-timeout (:timeout timeout
                                                             :host phost 
                                                             :port pport)
                        (socket:make-socket :remote-host phost
                                            :remote-port pport
                                            :format :bivalent
                                            :type net.aserve::*socket-stream-type*
                                            :nodelay t
                                            )))))
       elseif use-socket
         then ; persistent connection
              (setq sock use-socket)
         else 
              ;; check to see if it's in the cache first
              (let ((centry 
                     (and 
                      ;; preconditions
                      cache
                      (or (eq method :get)
                          (eq method :head))
                      (not (or query
                               basic-authorization
                               digest-authorization
                               headers))
                      
                      ;; if we get this far the response is cacheable
                      (setq cacheable t)
                      
                      ;; then it's ok to look in the check the cache
                      (lookup-in-client-cache cache
                                              uri
                                              cookies
                                              accept
                                              method))))
                (if* centry
                   then (return-from make-http-client-request centry)))
                                                     
              (setq sock
                (with-socket-connect-timeout (:timeout timeout
                                                       :host host
                                                       :port port)
                  (socket:make-socket :remote-host host
                                      :remote-port port
                                      :format :bivalent
                                      :type 
                                      net.aserve::*socket-stream-type*
                                      :nodelay t
                                               
                                      )))
              (if* ssl
                 then (setq sock
                        (apply #'convert-to-ssl-stream sock :host host args))))
                         
                                
  
      (if* (not use-socket)
         then ; a fresh socket, so set params
              ;; [gornskew 2026-07-25] Removed the Allegro-only
              ;; external-format stanza that was here (guarded
              ;; #+(and allegro (version>= 6 0))): dead code inside
              ;; this #-allegro defun, and Allegro's non-standard
              ;; (version>= ...) feature operator is a read-time
              ;; error on SBCL outside zacl's rewriting readtable.
              
      
              (if* net.aserve::*watch-for-open-sockets*
                 then (schedule-finalization 
                       sock 
                       #'net.aserve::check-for-open-socket-before-gc))
      
              #+io-timeout
              (if* (integerp timeout)
                 then (socket:socket-control 
                       sock 
                       :read-timeout timeout
                       :write-timeout timeout)))
              
      
      (if* query
         then (if* (and (eq method :post) (not content))
                 then ;; bug22337. add query to the body and set the content-type
                      (setq content (query-to-form-urlencoded
                                     query :external-format external-format)
                            content-type "application/x-www-form-urlencoded")
                 else ; add info the uri
                      ; must not blast a uri we were passed
                      (if* (not fresh-uri)
                         then (setq uri (net.uri:copy-uri uri)))
                      (setf (net.uri:uri-query uri)
                        ;; rfe12963: append query to the query
                        ;; part instead of clobbering it.
                        (query-to-form-urlencoded
                         (append (form-urlencoded-to-query
                                  (net.uri:uri-query uri)
                                  :external-format external-format)
                                 query)
                         :external-format external-format))))

      (let ((command (format nil "~a ~a ~a"
                             (string-upcase (string method))
                             (if* (eq method :connect)
                                then ;; deliver 'uri' untouched
                                     uri
                                else (if* proxy
                                        then (net.uri:render-uri uri nil)
                                        else (uri-path-etc uri)))
                             (string-upcase (string protocol)))))
        (format sock "~a~a" command crlf)
        (net.aserve::debug-format :xmit-client-request-command "~s" command))
      
      ; write often to trigger error if connection closed
      (if* use-socket then (force-output sock))
  
      ; always send a Host header, required for http/1.1 and a good idea
      ; for http/1.0.  But if the caller supplied a Host header in
      ; `headers', it is written below with the other headers and we
      ; must not emit a second one here -- a request must contain
      ; exactly one Host header field (RFC 7230 section 5.4).
      ; [gornskew patch 2026-07-20]
      (net.aserve::maybe-accumulate-log 
       (:xmit-client-request-headers "~s")
       (if* (find "host" headers
                  :key #'car
                  :test #'(lambda (name key) (string-equal name (string key))))
          thenret ; caller-supplied Host; written with the other headers
        elseif (not (eql scheme-default-port  port))
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Host: ~a:~a~a" host port crlf)
          else (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Host: ~a~a" host crlf))
        
        
       ; now the headers
       (if* (and keep-alive (eq protocol :http/1.0))
          then ; for http/1.1 keep alive is the default so no need 
               ; to express it
               (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Connection: Keep-Alive~a" crlf)
        elseif (and (not keep-alive) (eq protocol :http/1.1))
          then ; request it close for us
               (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Connection: close~a" crlf))
  
        
       (if* accept
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Accept: ~a~a" accept crlf))
  
  
       (if* compress
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Accept-Encoding: gzip~a"  crlf))
          
       ; some webservers (including AServe) have trouble with put/post
       ; requests without a body
       (if* (and (not content) (member method '(:put :post :patch)))
          then (setf content ""))

       ;; Content can be NIL, a single object or a list. Some objects
       ;; need to be converted to computed-content objects before processing.
       (labels ((canonicalize (content-piece)
                  (typecase content-piece
                    (pathname
                     (make-instance 'file-computed-content :filename content-piece))
                    (stream
                     (make-instance 'stream-computed-content :stream content-piece))
                    (otherwise
                     content-piece))))
         (setq content (mapcar #'canonicalize (if (listp content) content (list content)))))
        
       (if* content
          then (let ((computed-length 0))
                 (dolist (content-piece content)
                   (typecase content-piece
                     (string
                      (if* (null content-length)
                         then (incf computed-length 
                                    (native-string-sizeof 
                                     content-piece
                                     :external-format external-format))))
                   
                     ((array (unsigned-byte 8) (*)) 
                      (if* (null content-length)
                         then (incf computed-length (length content-piece))))
                     (computed-content
                      (let ((content-piece-length (get-content-length content-piece))
                            (content-piece-headers
                             (get-content-headers
                              content-piece :protocol protocol :headers (copy-tree headers))))
                        (setq headers (append headers content-piece-headers))
                        (if* (integerp content-piece-length)
                           then (incf computed-length content-piece-length)
                           else ;; we can't compute the length so
                                ;; don't specify any content-length 
                                ;; unless given explicitly by caller
                                (setq computed-length nil)
                                (return))))
                     (t (error "Illegal content array: ~s" content-piece))))
                
                 (if* (null content-length)
                    then (setq content-length computed-length))))
        
              
        
       (if* content-length
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Content-Length: ~s~a" content-length crlf))
      
       (if* cookies 
          then (setq cookie-string (compute-cookie-string uri cookies))
               (if* cookie-string
                  then (net.aserve::format-dif 
                        :xmit-client-request-headers
                        sock "Cookie: ~a~a" cookie-string crlf)))

       ;; Authorization info can come from three different places: from uri, from basic-authorization or from headers.
       ;; This code ensures that those three do not disagree with each other and result in equal final authorization hash.
       ;; It also ensures that authorization information will be written to :xmit-client-request-headers only once.
       (let* ((userinfo (when (net.uri:uri-userinfo uri) (delimited-string-to-list (net.uri:uri-userinfo uri) #\:)))
              (uri-auth (make-auth-hash (first userinfo) (or (second userinfo) "")))
              (basic-auth (make-auth-hash (car basic-authorization) (cdr basic-authorization)))
              (header-auth (cdr (assoc "Authorization" headers :test #'equalp)))
              (auth-candidates (remove-duplicates
                                (remove nil (list header-auth basic-auth uri-auth))
                                :test #'string=))
              (common-auth (car auth-candidates)))
    
         (when (> (length auth-candidates) 1)
           (error "Multiple conflicting authentication credentials supplied"))

         ;; If everything is OK and there is no authorization info in supplied headers - write it.
         ;; If authorization info is supplied in headers it will be written later when parsing headers.
         (if* (and (not header-auth)
                   common-auth)
            then (net.aserve::format-dif :xmit-client-request-headers
                                         sock "Authorization: ~a~a"
                                         common-auth
                                         crlf)))
        
       (if* proxy-basic-authorization
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Proxy-Authorization: ~a~a"
                                       (make-auth-hash
                                        (car proxy-basic-authorization)
                                        (cdr proxy-basic-authorization))
                                       crlf))
        
       (if* (and digest-authorization
                 (digest-response digest-authorization))
          then ; put out digest info
               (net.aserve::format-dif 
                :xmit-client-request-headers sock
                "Authorization: Digest username=~s, realm=~s, nonce=~s, uri=~s, qop=~a, nc=~a, cnonce=~s, response=~s~@[, opaque=~s~]~a"
                (digest-username digest-authorization)
                (digest-realm digest-authorization)
                (digest-nonce digest-authorization)
                (digest-uri digest-authorization)
                (digest-qop digest-authorization)
                (digest-nonce-count digest-authorization)
                (digest-cnonce digest-authorization)
                (digest-response digest-authorization)
                (digest-opaque digest-authorization)
                crlf))
               
                                      
                                      
  
       (if* user-agent
          then (if* (stringp user-agent)
                  thenret
                elseif (eq :aserve user-agent)
                  then (setq user-agent net.aserve::*aserve-version-string*)
                elseif (eq :netscape user-agent)
                  then (setq user-agent "Mozilla/4.7 [en] (WinNT; U)")
                elseif (eq :ie user-agent)
                  then (setq user-agent "Mozilla/4.0 (compatible; MSIE 5.01; Windows NT 5.0)")
                  else (error "Illegal user-agent value: ~s" user-agent))
               (net.aserve::format-dif :xmit-client-request-headers
                                       sock "User-Agent: ~a~a" user-agent crlf))
  
       (if* content-type
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Content-Type: ~a~a"
                                       content-type
                                       crlf))
        
       (if* headers
          then (dolist (header headers)
                 (net.aserve::format-dif :xmit-client-request-headers
                                         sock "~a: ~a~a" 
                                         (car header) (cdr header) crlf)))
       (if* use-socket then (force-output sock)))
      
  
      (write-string crlf sock)  ; final crlf
      
      ; send out the content if there is any.
      ; this has to be done differently so that if it looks like we're
      ; going to block doing the write we start another process do the
      ; the write.  

      ;; if there is an 'Expect: 100-continue' header, store the content
      ;; in the request header so it can be delivered upon receipt of a
      ;; 100 response.
      (let ((cont (cdr (assoc "Expect" headers :test #'string-equal)))
	    deferred-content)
	(if* (and cont (match-re "\\b100-continue\\b" cont :case-fold t :return nil))
	   then (setf deferred-content content)
		(net.aserve::debug-format
		 :xmit-client-request-body
		 "deferring delivery of request body due to Expect header.")
	   else (send-request-body sock content))
            
	(force-output sock)

	(make-instance 'client-request
	  :uri uri
	  :socket sock
	  :cookies cookies
          :cookie-string cookie-string
          :accept accept
	  :method method
	  :return-connection (if* keep-alive then :maybe)
	  :deferred-content deferred-content
          :cacheable cacheable
          )))))


;;; ------------------------------------------------------------------
;;; Allegro variant of the same client-side Host-header patch
;;; [gornskew 2026-07-25].  Body is verbatim from aserve 1.3.89's
;;; client.cl (franzinc/aserve @ fbc7a98, matching the aserve
;;; loaded in the ACL 11.0 image incl. patch aserve.002; NOTE the
;;; install tree's src/aserve/ is OLDER than the shipped fasl and
;;; lacks the 1.3.89 timeout keywords), with two changes:
;;;   1. The identical one-line Host-emission fix as the #-allegro
;;;      copy above (marked "[gornskew patch 2026-07-20]").
;;;   2. Allegro's non-standard #+(version>= ...) reader conditionals
;;;      statically resolved for ACL >= 6, because SBCL validates
;;;      feature-expression operators even inside suppressed
;;;      (#+allegro-guarded) code and errors at read time.
;;; FLAG -- remove when Franz ships the upstream fix (report
;;; submitted to Franz 2026-07; see tmp/aserve-host-patch-upstream.md).
;;; ------------------------------------------------------------------

#+allegro
(in-package :net.aserve.client)

#+allegro
(defun make-http-client-request (uri &rest args
				 &key 
				 (method  :get)  ; :get, :post, ....
				 (protocol  :http/1.1)
				 keep-alive 
				 (accept "*/*") 
				 cookies  ; nil or a cookie-jar
				 basic-authorization
				 digest-authorization
				 compress
				 content
				 content-length 
				 content-type
				 query
				 headers
				 proxy
				 proxy-basic-authorization
				 no-proxy
				 user-agent
				 (external-format 
				  *default-aserve-external-format*)
				 ssl
				 ssl-args
				 ssl-method
				 timeout
				 certificate
				 key
				 certificate-password
				 ca-file
				 ca-directory
                                 crl-file
                                 crl-check
				 verify
				 max-depth
				 connection
				 use-socket
                                 cache  ;; client-cache object
                                 connect-timeout 
                                 read-timeout 
                                 write-timeout
				 )
  
  ;; 	        scheme  proxy  ssl    do
  ;;            ------  -----  ---    --
  ;;		http    nil    nil    http
  ;;		http    nil    t      ssl
  ;;		https   nil    any    ssl
  ;;		http    nonnil any    http to proxy 
  ;;		https   nonnil any    connect and https through tunnel
  ;;
  ;; (note if proxy given but host is on the no-proxy list then
  ;;  proxy is set to nil for this call)
  ;;

  (declare (ignorable timeout certificate key certificate-password ca-file 
		      ca-directory crl-file crl-check verify max-depth 
                      ssl-method ssl-args))
  
  
  (if* (and connection (not use-socket))
     then ; try using it
	  (handler-case (return-from make-http-client-request
			  (apply #'make-http-client-request 
				 uri
				 :use-socket connection
				 args))
	    (error (c)
	      (declare (ignore c))
	      (ignore-errors (close connection))
              ; drop into code to do it normally
	      )))
  
  (if* (and (not use-socket)
            proxy)
     then (multiple-value-setq (use-socket proxy)
            (apply #'maybe-setup-proxy-tunnel uri args)))
                                      
            
          
  (let (host sock port fresh-uri scheme-default-port cookie-string cacheable)
    ;; start a request
    (with-stream-closed-on-failure (sock)
      ;; CONNECT method requests do not require a uri
      ;; but do require a proxy host:port.
      (if* (eq method :connect)
         then (if* (not proxy)
                 then (error "A proxy argument must be supplied when making a connect request."))
         else ; parse the uri we're accessing
              (if* (not (typep uri 'net.uri:uri))
                 then (setq uri (net.uri:parse-uri uri)
                            fresh-uri t))
      
              ; make sure it's an http uri
              (case (or (net.uri:uri-scheme uri) :http)
                (:http nil)
                (:https (setq ssl t))
                (t (error "Can only do client access of http or https uri's, not ~s" uri)))
    
              ; make sure that there's a host
              (if* (null (setq host (net.uri:uri-host uri)))
                 then (error "need a host in the client request: ~s" uri))
  
              (setq scheme-default-port
                (case (or (net.uri:uri-scheme uri) (if* ssl 
                                                      then :https
                                                      else :http))
                  (:http 80)
                  (:https 443)))
      
              ; default the port to what's appropriate for http or https
              (setq port (or (net.uri:uri-port uri) scheme-default-port)))
      
      (if* proxy
	 then ; see if the no-proxy list disables
              ; the proxy for this call
	      (if* (and no-proxy (atom no-proxy))
		 then ; in case just a single string given
		      (setq no-proxy (list no-proxy)))
	      
              (setq proxy (process-no-proxy host proxy no-proxy)))
				  
	      
      (if* proxy
         then ; sent request through a proxy server
              (assert (stringp proxy) (proxy) 
                "proxy value ~s should be a string" proxy)
              (multiple-value-bind (phost pport)
                  (net.aserve::get-host-port proxy)
                (if* (null phost)
                   then (error "proxy arg should have form \"foo.com\" ~
  or \"foo.com:8000\", not ~s" proxy))
                
                (setq sock 
                  (or use-socket
                      (with-socket-connect-timeout (:timeout (or connect-timeout timeout)
                                                             :host phost 
                                                             :port pport)
                        (wrap-enable-keepalive
                         (socket:make-socket :remote-host phost
                                             :remote-port pport
                                             :format :bivalent
                                             :type net.aserve::*socket-stream-type*
                                             :nodelay t
                                             ))))))
       elseif use-socket
         then ; persistent connection
              (setq sock use-socket)
         else 
              ;; check to see if it's in the cache first
              (let ((centry 
                     (and 
                      ;; preconditions
                      cache
                      (or (eq method :get)
                          (eq method :head))
                      (not (or query
                               basic-authorization
                               digest-authorization
                               headers))
                      
                      ;; if we get this far the response is cacheable
                      (setq cacheable t)
                      
                      ;; then it's ok to look in the check the cache
                      (lookup-in-client-cache cache
                                              uri
                                              cookies
                                              accept
                                              method))))
                (if* centry
                   then (return-from make-http-client-request centry)))

	      (flet ((make-new ()
		       (setq sock
			 (with-socket-connect-timeout (:timeout (or connect-timeout timeout)
								:host host
								:port port)
			   (wrap-enable-keepalive
			    (socket:make-socket :remote-host host
						:remote-port port
						:format :bivalent
						:type 
						net.aserve::*socket-stream-type*
						:nodelay t
                                               
						)))))
		     (make-ssl () 
		       (setq sock
                        (apply #'convert-to-ssl-stream sock :host host args)))
		     )
		(cond ((null ssl)
		       ;; Without SSL, all we need is a socket.
		       (make-new))
		      ((null *aserve-client-handshake-lock*)
		       ;; With SSL, we need to prepare the stream for SSL.
		       (make-new)
		       (make-ssl))
		      (t (mp:with-process-lock (*aserve-client-handshake-lock*)
			   ;; By default. we take this path to serialize client
			   ;; handshakes.  This avoids a race that causes connections
			   ;; to fail occasionally. [rfe16663] [rfe16686]
			   (make-new)
			   (make-ssl)
			   (funcall 'socket::ssl-do-handshake sock))))))                                
  
      (if* (not use-socket)
         then ; a fresh socket, so set params
              ;; [gornskew] guard #+(and allegro (version>= 6 0))
              ;; statically resolved (true on ACL >= 6):
              (let ((ef (find-external-format external-format)))
                (net.aserve::warn-if-crlf ef)
                (setf (stream-external-format sock) ef))
      
              (if* net.aserve::*watch-for-open-sockets*
                 then (schedule-finalization 
                       sock 
                       #'net.aserve::check-for-open-socket-before-gc))
      
              #+io-timeout
              (if* (integerp timeout)
                 then (socket:socket-control 
                       sock 
                       :read-timeout (or read-timeout timeout)
                       :write-timeout (or write-timeout timeout))))
              
      
      (if* query
         then (if* (and (eq method :post) (not content))
                 then ;; bug22337. add query to the body and set the content-type
                      (setq content (query-to-form-urlencoded
                                     query :external-format external-format)
                            content-type "application/x-www-form-urlencoded")
                 else ; add info the uri
                      ; must not blast a uri we were passed
                      (if* (not fresh-uri)
                         then (setq uri (net.uri:copy-uri uri)))
                      (setf (net.uri:uri-query uri)
                        ;; rfe12963: append query to the query
                        ;; part instead of clobbering it.
                        (query-to-form-urlencoded
                         (append (form-urlencoded-to-query
                                  (net.uri:uri-query uri)
                                  :external-format external-format)
                                 query)
                         :external-format external-format))))

      (let ((command (format nil "~a ~a ~a"
                             (string-upcase (string method))
                             (if* (eq method :connect)
                                then ;; deliver 'uri' untouched
                                     uri
                                else (if* proxy
                                        then (net.uri:render-uri uri nil)
                                        else (uri-path-etc uri)))
                             (string-upcase (string protocol)))))
        (format sock "~a~a" command crlf)
        (net.aserve::debug-format :xmit-client-request-command "~s" command))
      
      ; write often to trigger error if connection closed
      (if* use-socket then (force-output sock))
  
      ; always send a Host header, required for http/1.1 and a good idea
      ; for http/1.0.  But if the caller supplied a Host header in
      ; `headers', it is written below with the other headers and we
      ; must not emit a second one here -- a request must contain
      ; exactly one Host header field (RFC 7230 section 5.4).
      ; [gornskew patch 2026-07-20]
      (net.aserve::maybe-accumulate-log 
       (:xmit-client-request-headers "~s")
       (if* (find "host" headers
                  :key #'car
                  :test #'(lambda (name key) (string-equal name (string key))))
          thenret ; caller-supplied Host; written with the other headers
        elseif (not (eql scheme-default-port  port))
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Host: ~a:~a~a" host port crlf)
          else (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Host: ~a~a" host crlf))
        
        
       ; now the headers
       (if* (and keep-alive (eq protocol :http/1.0))
          then ; for http/1.1 keep alive is the default so no need 
               ; to express it
               (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Connection: Keep-Alive~a" crlf)
        elseif (and (not keep-alive) (eq protocol :http/1.1))
          then ; request it close for us
               (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Connection: close~a" crlf))
  
        
       (if* accept
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Accept: ~a~a" accept crlf))
  
  
       (if* compress
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Accept-Encoding: gzip~a"  crlf))
          
       ; some webservers (including AServe) have trouble with put/post
       ; requests without a body
       (if* (and (not content) (member method '(:put :post :patch)))
          then (setf content ""))

       ;; Content can be NIL, a single object or a list. Some objects
       ;; need to be converted to computed-content objects before processing.
       (labels ((canonicalize (content-piece)
                  (typecase content-piece
                    (pathname
                     (make-instance 'file-computed-content :filename content-piece))
                    (stream
                     (make-instance 'stream-computed-content :stream content-piece))
                    (restartable-function-input-stream
                     (make-instance 'stream-computed-content 
                       :stream (create-new-rfis-stream content-piece)))
                    (otherwise
                     content-piece))))
         (setq content (mapcar #'canonicalize (if (listp content) content (list content)))))
        
       (if* content
          then (let ((computed-length 0))
                 (dolist (content-piece content)
                   (typecase content-piece
                     ((array character (*))
                      (if* (null content-length)
                         then (incf computed-length 
                                    (native-string-sizeof 
                                     content-piece
                                     :external-format external-format))))
                   
                     ((array (unsigned-byte 8) (*)) 
                      (if* (null content-length)
                         then (incf computed-length (length content-piece))))
                     (computed-content
                      (let ((content-piece-length (get-content-length content-piece))
                            (content-piece-headers
                             (get-content-headers
                              content-piece :protocol protocol :headers (copy-tree headers))))
                        (setq headers (append headers content-piece-headers))
                        (if* (integerp content-piece-length)
                           then (incf computed-length content-piece-length)
                           else ;; we can't compute the length so
                                ;; don't specify any content-length 
                                ;; unless given explicitly by caller
                                (setq computed-length nil)
                                (return))))
                     (t (error "Illegal content array: ~s" content-piece))))
                
                 (if* (null content-length)
                    then (setq content-length computed-length))))
        
              
        
       (if* content-length
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Content-Length: ~s~a" content-length crlf))
      
       (if* cookies 
          then (setq cookie-string (compute-cookie-string uri cookies))
               (if* cookie-string
                  then (net.aserve::format-dif 
                        :xmit-client-request-headers
                        sock "Cookie: ~a~a" cookie-string crlf)))

       ;; Authorization info can come from three different places: from uri, from basic-authorization or from headers.
       ;; This code ensures that those three do not disagree with each other and result in equal final authorization hash.
       ;; It also ensures that authorization information will be written to :xmit-client-request-headers only once.
       (let* ((userinfo (when (net.uri:uri-userinfo uri) 
                          (net.aserve::split-on-char-once  (net.uri:uri-userinfo uri) #\:)))
              (uri-auth (make-auth-hash (first userinfo) (or (second userinfo) "")))
              (basic-auth (make-auth-hash (car basic-authorization) (cdr basic-authorization)))
              (header-auth (cdr (assoc "Authorization" headers :test #'equalp)))
              (auth-candidates (remove-duplicates
                                (remove nil (list header-auth basic-auth uri-auth))
                                :test #'string=))
              (common-auth (car auth-candidates)))
    
         (when (> (length auth-candidates) 1)
           (error "Multiple conflicting authentication credentials supplied"))

         ;; If everything is OK and there is no authorization info in supplied headers - write it.
         ;; If authorization info is supplied in headers it will be written later when parsing headers.
         (if* (and (not header-auth)
                   common-auth)
            then (net.aserve::format-dif :xmit-client-request-headers
                                         sock "Authorization: ~a~a"
                                         common-auth
                                         crlf)))
        
       (if* proxy-basic-authorization
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Proxy-Authorization: ~a~a"
                                       (make-auth-hash
                                        (car proxy-basic-authorization)
                                        (cdr proxy-basic-authorization))
                                       crlf))
        
       (if* (and digest-authorization
                 (digest-response digest-authorization))
          then ; put out digest info
               (net.aserve::format-dif 
                :xmit-client-request-headers sock
                "Authorization: Digest username=~s, realm=~s, nonce=~s, uri=~s, qop=~a, nc=~a, cnonce=~s, response=~s~@[, opaque=~s~]~a"
                (digest-username digest-authorization)
                (digest-realm digest-authorization)
                (digest-nonce digest-authorization)
                (digest-uri digest-authorization)
                (digest-qop digest-authorization)
                (digest-nonce-count digest-authorization)
                (digest-cnonce digest-authorization)
                (digest-response digest-authorization)
                (digest-opaque digest-authorization)
                crlf))
               
                                      
                                      
  
       (if* user-agent
          then (if* (stringp user-agent)
                  thenret
                elseif (eq :aserve user-agent)
                  then (setq user-agent net.aserve::*aserve-version-string*)
                elseif (eq :netscape user-agent)
                  then (setq user-agent "Mozilla/4.7 [en] (WinNT; U)")
                elseif (eq :ie user-agent)
                  then (setq user-agent "Mozilla/4.0 (compatible; MSIE 5.01; Windows NT 5.0)")
                  else (error "Illegal user-agent value: ~s" user-agent))
               (net.aserve::format-dif :xmit-client-request-headers
                                       sock "User-Agent: ~a~a" user-agent crlf))
  
       (if* content-type
          then (net.aserve::format-dif :xmit-client-request-headers
                                       sock "Content-Type: ~a~a"
                                       content-type
                                       crlf))
        
       (if* headers
          then (dolist (header headers)
                 (net.aserve::format-dif :xmit-client-request-headers
                                         sock "~a: ~a~a" 
                                         (car header) (cdr header) crlf)))
       (if* use-socket then (force-output sock)))
      
  
      (write-string crlf sock)  ; final crlf
      
      ; send out the content if there is any.
      ; this has to be done differently so that if it looks like we're
      ; going to block doing the write we start another process do the
      ; the write.  

      ;; if there is an 'Expect: 100-continue' header, store the content
      ;; in the request header so it can be delivered upon receipt of a
      ;; 100 response.
      (let ((cont (cdr (assoc "Expect" headers :test #'string-equal)))
	    deferred-content)
	(if* (and cont (match-re "\\b100-continue\\b" cont :case-fold t :return nil))
	   then (setf deferred-content content)
		(net.aserve::debug-format
		 :xmit-client-request-body
		 "deferring delivery of request body due to Expect header.")
	   else (send-request-body sock content))
            
	(force-output sock)

	(make-instance 'client-request
	  :uri uri
	  :socket sock
	  :cookies cookies
          :cookie-string cookie-string
          :accept accept
	  :method method
	  :return-connection (if* keep-alive then :maybe)
	  :deferred-content deferred-content
          :cacheable cacheable
          )))))

