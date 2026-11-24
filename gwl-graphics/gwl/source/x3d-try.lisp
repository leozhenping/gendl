(in-package :gwl)


;; two test addresses, a developer's: offered in a developer's image, or
;; where a deployment lists them (*developer-portals*)

(publish :path "/x3d-box-red"
	 :function (developer-portal-function
                    "/x3d-box-red"
                    #'(lambda(req ent)
                        (with-http-response (req ent)
                          (with-http-body (req ent)
                            (let ((*stream* *html-stream*))
                              (with-cl-who ()
                                (:shape (:appearance ((:material :diffusecolor "1 0 0"))) ((:box :size "10 20 30"))))))))))


(publish :path "/x3d-box-blue"
	 :function (developer-portal-function
                    "/x3d-box-blue"
                    #'(lambda(req ent)
                        (with-http-response (req ent)
                          (with-http-body (req ent)
                            (let ((*stream* *html-stream*))
                              (with-cl-who ()
                                (:shape (:appearance ((:material :diffusecolor "0 0 1"))) ((:box :size "10 20 30"))))))))))
