(in-package :gdl-user)

(gwl:define-package :gendl-lisply
    (:export #:initialize-lisply-endpoints
             #:publish-lisply-endpoints
             #:enable-lisply!
             #:*publish-lisply?*
             #:describe-object-type
             #:gendl-messages
             #:gendl-messages-text
             #:gendl-check
             #:gendl-check-text
             #:*lisply-doc-providers*
             #:register-lisply-doc
             #:lisply-doc-list
             #:fetch-lisply-doc
             #:lisply-bot-instructions))

