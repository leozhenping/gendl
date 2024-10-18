(in-package :gdl-user)


(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-object trickle-top ()

    :computed-slots
    ((a "aye")
     (b "bee")
     )


    :trickle-down-slots (a)

    :objects
    ((kid-1 :type 'trickle-down-1)))


  (define-object trickle-down-1 ()))


(define-object-amendment trickle-top ()
  :trickle-down-slots (a b))
