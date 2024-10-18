(in-package :gdl-lift-tests)

(define-object-amendment trickle-top ()

  :computed-slots
  ((regression-test-data (list :kid-1-a (the kid-1 a)
                               :kid-1-b (ignore-errors (the kid-1 b))
                               :kid-1-c (the kid-1 c)
                               :kid-1-d (the kid-1 d))))
  :trickle-down-slots (d))

;;(register-test-definition 'trickle-top)
