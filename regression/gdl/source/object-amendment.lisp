(in-package :gdl-lift-tests)


(define-object trickle-top ()

  :computed-slots
  ((a "aye")
   (b "bee")
   (c "cee")

   (d "dee"))

  :trickle-down-slots (a)

  :objects
  ((kid-1 :type 'trickle-down-1
	  :c (the c))))

(define-object trickle-down-1 () :input-slots (c))

(register-test-definition 'trickle-top)



