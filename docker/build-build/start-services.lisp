(in-package :common-lisp-user)


(defun exit-on-signal (signo)
  (format t "~&received ~A~%"
	  (trivial-signal:signal-name signo))
  (case signo
    ((15 9) (uiop:quit 0))
    (t (format t "Doing nothing.~%"))))

(setf (trivial-signal:signal-handler :term) #'exit-on-signal)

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
    
    (values)

    ))






