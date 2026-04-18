(in-package :common-lisp-user)

;; now run `kill -15 $PID` on the terminal to run `exit-on-signal`


(flet ((true? (val) (and val (not (or (and (stringp val)
                                           (or (string-equal val "false")
                                               (string-equal val "0")
                                               (string-equal val "")
                                               (string-equal val "nil")))
                                      (and (numberp val) (zerop val)))))))
  (let ((start-http? (true? (uiop:getenv "START_HTTP")))
        (start-https? (true? (uiop:getenv "START_HTTPS")))
        (start-swank? (true? (uiop:getenv "START_SWANK")))
        (start-telnet? (true? (uiop:getenv "START_TELNET"))))

    (format t "Starting Lisp Services...~%")
    (format t "START_HTTP: ~a~%" (uiop:getenv "START_HTTP"))
    (format t "START_HTTPS: ~a~%" (uiop:getenv "START_HTTPS"))
    (format t "START_SWANK: ~a~%" (uiop:getenv "START_SWANK"))
    (format t "START_TELNET: ~a~%" (uiop:getenv "START_TELNET"))
    

    (when start-http? (gendl:start-gendl!))
    (when start-https? (gwl:start-gwl :https? t))
    (when start-swank?
      (swank:create-server
       :port (parse-integer (or (uiop:getenv "SWANK_PORT") 4200))
       :interface "0.0.0.0" :dont-close t))
    ;;

    (when start-telnet?
      (error "telnet not implemented yet")
      ;; when and if we get a working telent server.
      ;; (telnetd:telnetd :port (uiop:getenv "TELNET_PORT"))
      )

    (format t "Initializing Lisply Endpoints...~%")
    (gendl-lisply:initialize-lisply-endpoints)

    (format t "Gendl Container Startup is Complete.~%")

    ;; Load optional per-deployment initialization.
    ;; This file runs AFTER HTTP, SWANK, and lisply are all up.
    ;; Set GDL_SERVICES_INIT env var to the path, or it defaults
    ;; to ~/gdl-services-init.cl
    (let ((init-file (or (uiop:getenv "GDL_SERVICES_INIT")
                         (namestring
                          (merge-pathnames "gdl-services-init.cl"
                                           (user-homedir-pathname))))))
      (when (and init-file
                         (probe-file init-file)
                         (not (glisp:file-directory-p init-file)))
        (format t "Loading services init: ~a~%" init-file)
        (handler-case (load init-file)
          (error (c)
            (format t "ERROR in ~a: ~a~%" init-file c)))))
    
    (values)
    
    ))






