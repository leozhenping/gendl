(in-package :common-lisp-user)

(let ((start-http? (uiop:getenv "START_HTTP"))
      (start-https? (uiop:getenv "START_HTTPS"))
      (start-swank? (uiop:getenv "START_SWANK"))
      (start-telnet? (uiop:getenv "START_TELNET")))

  (when start-http? (gendl:start-gendl!))
  (when start-https? (gwl:start-gwl! :https? t))
  (when start-swank? (swank:create-server :port (uiop:getenv "SWANK_PORT")
                                          :interface "0.0.0.0" :dont-close t))
  ;;

  (when start-telnet?
    (error "telnet not implemented yet")
    ;; when and if we get a working telent server.
    ;; (telnetd:telnetd :port (uiop:getenv "TELNET_PORT"))
    )

  (values)

  )




