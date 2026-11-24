(in-package :common-lisp-user)

;; now run `kill -15 $PID` on the terminal to run `exit-on-signal`

;;; --- The services-init report -----------------------------------------
;;;
;;; The per-deployment init file (GDL_SERVICES_INIT, default
;;; ~/gdl-services-init.cl) is where a deployment publishes its apps,
;;; so a form failing in it is the most likely way a running container
;;; is nevertheless an outage -- and until 2026-09-04 the only trace was
;;; one "ERROR in ..." line in the container's stdout, invisible to
;;; anything inside the stack.  The file is now loaded one top-level
;;; form at a time, each under its own handler, and the outcome is
;;; left in *SERVICES-INIT-REPORT* for a monitor to read (the
;;; eyes-only-metrics endpoint carries a summary of it).
;;;
;;; A form that fails to EVALUATE is recorded and the load goes on:
;;; a later, independent publish still comes up, and the forms that
;;; publish the report's own carrier get their chance to run.  A form
;;; that fails to READ ends the load, since the stream cannot be
;;; resynchronised past it; the report says so.

(defvar *services-init-report* nil
  "Plist for the most recent services-init load, or NIL before one:
(:file namestring :started ut :finished ut :forms n-evaluated
 :errors ((:form n :head \"(the form...)\" :error \"message\") ...)
 :halted t-when-a-read-error-ended-the-load).")

(defun services-init-form-head (form)
  "FORM printed short enough to name it in a report."
  (let ((s (ignore-errors
             (let ((*print-length* 4) (*print-level* 2)
                   (*print-case* :downcase) (*print-pretty* nil))
               (prin1-to-string form)))))
    (cond ((null s) "<unprintable form>")
          ((> (length s) 80) (concatenate 'string (subseq s 0 77) "..."))
          (t s))))

(defun services-init-condition-string (c)
  (or (ignore-errors (let ((*print-pretty* nil)) (format nil "~a" c)))
      (ignore-errors (format nil "~a" (type-of c)))
      "unprintable condition"))

(defun load-services-init (init-file)
  "Load INIT-FILE form by form as described above; leave and return
*SERVICES-INIT-REPORT*."
  (let ((file (namestring init-file))
        (started (get-universal-time))
        (forms 0) (errors nil) (halted nil))
    (format t "Loading services init: ~a~%" file)
    (with-open-file (in init-file :external-format :default)
      (let ((*package* (find-package :common-lisp-user))
            (*readtable* *readtable*)
            (*load-pathname* (pathname init-file))
            (*load-truename* (truename init-file))
            (eof (list :eof)))
        (loop
          (let ((form (handler-case (read in nil eof)
                        (error (c)
                          (let ((msg (services-init-condition-string c)))
                            (push (list :form (1+ forms) :head "<unreadable form>"
                                        :error msg)
                                  errors)
                            (format t "ERROR reading ~a after form ~a: ~a -- remaining forms skipped~%"
                                    file forms msg)
                            (setq halted t)
                            eof)))))
            (when (eq form eof) (return))
            (incf forms)
            (handler-case (eval form)
              (error (c)
                (let ((head (services-init-form-head form))
                      (msg (services-init-condition-string c)))
                  (push (list :form forms :head head :error msg) errors)
                  (format t "ERROR in ~a, form ~a ~a: ~a~%" file forms head msg))))))))
    (setq *services-init-report*
          (list :file file :started started :finished (get-universal-time)
                :forms forms :errors (nreverse errors) :halted halted))
    (format t "Services init ~a: ~a form~:p evaluated, ~a error~:p~a~%"
            file forms (length (getf *services-init-report* :errors))
            (if halted " (halted on a read error)" ""))
    *services-init-report*))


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
       :port (parse-integer (or (uiop:getenv "SWANK_PORT") "4200"))
       :interface "0.0.0.0" :dont-close t))
    ;;

    (when start-telnet?
      (error "telnet not implemented yet")
      ;; when and if we get a working telent server.
      ;; (telnetd:telnetd :port (uiop:getenv "TELNET_PORT"))
      )

    ;; Lisply is opt-in in gendl; a container serves MCP clients, so it
    ;; opts in here.
    (format t "Enabling Lisply Endpoints...~%")
    (gendl-lisply:enable-lisply!)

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
        ;; form by form, outcome in *services-init-report* (see top)
        (load-services-init init-file)))
    
    (values)
    
    ))






