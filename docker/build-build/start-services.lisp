(in-package :common-lisp-user)

(let ((start-http? (equalp (uiop:getenv "START_HTTP") "true"))
      (start-https? (equalp (uiop:getenv "START_HTTPS") "true"))
      (start-swank? (equalp (uiop:getenv "START_SWANK") "true"))
      (start-telnet? (equalp (uiop:getenv "START_TELNET") "true")))

  (when start-http? (gendl:start-gendl!))
  (when start-https? (gwl:start-gwl :https? t))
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




