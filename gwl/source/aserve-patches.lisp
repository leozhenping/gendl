;;
;; Patch to allegroserve to make file uplaods work in non-allegro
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
