;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gdl)

(glisp:define-constant 2pi (* 2 pi)
  "Number (Constant). Twice the internal Lisp value for pi.")

(glisp:define-constant pi/2 (/ pi 2)
  "Number (Constant). Half the internal Lisp value for pi.")

(glisp:define-constant +phi+ 1.618
  "Number (Constant). The Golden Ratio.")

(defparameter *zero-epsilon* 0.001
  "Number. The value used to test for closeness to zero in some functions. Defaults to 0.001")

(glisp:define-constant +kappa+ 0.5522847498307936d0)

(defvar *current-version* nil)

(defparameter *force-restore-slot-default?* nil)

(defparameter *override-non-settables?* nil
  "Boolean. What `set-slot!` does with a message that is not settable --
not declared `:settable`, and not a required input.  With nil, the
default since 2026-10-29, the set is refused with a continuable error
of type `non-settable-slot` (its restart sets the slot anyway); with t
it goes ahead after a `non-settable-slot-warning`.  Either way the
attempt is counted in `*non-settable-sets*` and reported to
`*non-settable-set-hook*`.  The default was t, warn and set, through
the first builds of 1599; an application that still sets slots it
never declared settable can `(setq gdl:*override-non-settables?* t)`
in its init file while it cleans them up, and read
`(gdl:non-settable-sets)` to see what is left.")

;;; What set-slot! signals for a message that is not settable, in either
;;; kernel (gendl-mop's not-settable is a subclass).  The report is one
;;; line, grep-stable across releases in its first words, with the time
;;; and the value's type at the end for a server log.

(define-condition non-settable-slot-condition ()
  ((object :initarg :object :reader non-settable-object)
   (slot :initarg :slot :reader non-settable-slot-name)
   (value :initarg :value :reader non-settable-value))
  (:documentation "The object, the slot keyword and the value offered, carried by the error `non-settable-slot` and the warning `non-settable-slot-warning`."))

(defun report-non-settable (condition stream &optional (tail ""))
  (let ((object (non-settable-object condition)))
    (format stream "The slot ~s is not settable in ~a of type ~a.~a [~a, value of type ~a]"
            (non-settable-slot-name condition)
            (ignore-errors (cons 'the (reverse (the-object object root-path))))
            (ignore-errors (the-object object type))
            tail
            (iso-8601-date (get-universal-time) :include-time? t)
            (type-of (non-settable-value condition)))))

(define-condition non-settable-slot (non-settable-slot-condition error) ()
  (:report (lambda (c s) (report-non-settable c s))))

(define-condition non-settable-slot-warning (non-settable-slot-condition warning) ()
  (:report (lambda (c s) (report-non-settable c s " Setting it anyway."))))

(defparameter *identity-messages* '(:%name% :%parent% :%aggregate% :%index%)
  "The inputs of vanilla-mixin* that say where an instance stands in
its tree, given by make-object and the sequence machinery when the
instance is made and never computed.  As inputs they are settable
(gwl's remote objects set %name% and %index%), so they are in every
settable table, but `restore-all-defaults!` and `restore-node!` leave
them alone: unbound, %name% or %parent% recompute by asking the
parent for the input of the instance's own name, which needs them,
without end.")

(defvar *non-settable-set-hook* nil
  "Nil, or a function of four arguments called from `set-slot!` on every
attempt to set a message that is not settable, before the refusal or
the warning: the object, the slot keyword, the value, and the action,
:refused or :overridden.  An application's own logging goes here; an
error in the hook is ignored.")

(defvar *non-settable-sets* (make-hash-table :test #'equal)
  "Every attempt to set a non-settable message, counted by (type . slot),
whatever `*override-non-settables?*` says.  `non-settable-sets` lists
it; `clear-non-settable-sets` empties it.")

(defvar *non-settable-sets-lock* (glisp:make-recursive-lock "gdl non-settable sets"))

(defun non-settable-sets ()
  "Alist ((type . slot) . count) of the attempts counted so far, most frequent first."
  (let (result)
    (glisp:with-recursive-lock-held (*non-settable-sets-lock*)
      (maphash #'(lambda (key count) (push (cons key count) result)) *non-settable-sets*))
    (sort result #'> :key #'cdr)))

(defun clear-non-settable-sets ()
  "Void.  Forget the counts."
  (glisp:with-recursive-lock-held (*non-settable-sets-lock*) (clrhash *non-settable-sets*))
  nil)

(defun %note-non-settable-set% (object slot value override? &optional (condition 'non-settable-slot))
  "Count the attempt, report it to the hook, and signal: a continuable
error of type CONDITION unless OVERRIDE?, a `non-settable-slot-warning`
with it.  Returns normally when the set is to go ahead."
  (glisp:with-recursive-lock-held (*non-settable-sets-lock*)
    (incf (gethash (cons (type-of object) slot) *non-settable-sets* 0)))
  (when *non-settable-set-hook*
    (ignore-errors (funcall *non-settable-set-hook* object slot value (if override? :overridden :refused))))
  (if override?
      (warn 'non-settable-slot-warning :object object :slot slot :value value)
      (cerror "Set the slot anyway." condition :object object :slot slot :value value))
  nil)

;;; A set made from inside a cached computation (2026-11-19).
;;;
;;; set-slot!, restore-slot-default! and update! change the model.  A
;;; cached computation -- the body of a computed slot, a child's input, a
;;; cached function, or a plain function that one of those calls -- is
;;; working an answer out FROM the model.  One that changes the model as
;;; it goes leaves its own dependency records in a state nothing else
;;; produces, and with other threads reading it is the one case the
;;; kernel's invalidation walk has to treat specially.  Bashing belongs
;;; in the body of a function called from outside any computation: a
;;; request handler, a :functions message sent from one, the REPL.
;;;
;;; *notify-cons* is bound, on a thread, for exactly the time a cached
;;; computation runs on it, so these three operations can tell.  Since
;;; this date every such call is counted and handed to a hook, whatever
;;; the caller said about warnings; set-slot! has warned of it for years,
;;; but a caller could turn the warning off and nothing was kept.  The
;;; count is how the cases are found in a running application; what is to
;;; be done about each is the application's to decide while that is so.

(define-condition set-inside-computation-condition ()
  ((operation :initarg :operation :reader set-inside-computation-operation)
   (object :initarg :object :reader set-inside-computation-object)
   (slot :initarg :slot :reader set-inside-computation-slot)
   (computing-object :initarg :computing-object :reader set-inside-computation-computing-object)
   (computing-slot :initarg :computing-slot :reader set-inside-computation-computing-slot))
  (:documentation "What was done (:set-slot!, :restore-slot-default! or :update!), to which object and slot (the slot is NIL for :update!), and the object and slot whose cached computation was running when it was done.  Carried by `set-inside-computation-warning`."))

(defun report-set-inside-computation (condition stream)
  (flet ((place (object slot)
           (let ((path (ignore-errors (reverse (the-object object root-path)))))
             (cons 'the (if slot (append path (list slot)) path)))))
    (let ((object (set-inside-computation-object condition))
          (computing-object (set-inside-computation-computing-object condition)))
      (format stream "~(~a~) on ~s, in an object of type ~a, was called from inside the computation of ~s, in an object of type ~a.  A cached computation should not change the model. [~a]"
              (set-inside-computation-operation condition)
              (place object (set-inside-computation-slot condition))
              (ignore-errors (the-object object type))
              (place computing-object (set-inside-computation-computing-slot condition))
              (ignore-errors (the-object computing-object type))
              (iso-8601-date (get-universal-time) :include-time? t)))))

(define-condition set-inside-computation-warning (set-inside-computation-condition warning) ()
  (:report report-set-inside-computation))

(defparameter *set-inside-computation-warnings* :first
  "T, :first or NIL.  When `set-slot!`, `restore-slot-default!` or
`update!` is called from inside a cached computation: T warns every time
(`set-inside-computation-warning`), :first, the default, warns the first
time each distinct case is counted, and NIL never warns.  Every call is
counted in `*sets-inside-computations*` and handed to
`*set-inside-computation-hook*` whatever this says.")

(defvar *set-inside-computation-hook* nil
  "Nil, or a function of five arguments called on every `set-slot!`,
`restore-slot-default!` or `update!` made from inside a cached
computation: the operation (:set-slot!, :restore-slot-default! or
:update!), the object, the slot keyword (NIL for :update!), and the
object and slot keyword whose computation was running.  An application's
own logging goes here; an error in the hook is ignored.")

(defvar *sets-inside-computations* (make-hash-table :test #'equal)
  "Every `set-slot!`, `restore-slot-default!` and `update!` made from
inside a cached computation, counted by (operation type slot
computing-type computing-slot).  `sets-inside-computations` lists it;
`clear-sets-inside-computations` empties it.")

(defvar *sets-inside-computations-lock* (glisp:make-recursive-lock "gdl sets inside computations"))

(defvar *set-inside-computation-exempt?* nil
  "Bound to T by the kernel around a change it makes itself while a
computation runs (the `update!` of a child object being used again), so
that it is not counted as the application's.")

(defun sets-inside-computations ()
  "Alist ((operation type slot computing-type computing-slot) . count) of
the sets, restores and updates made from inside a cached computation and
counted so far, most frequent first."
  (let (result)
    (glisp:with-recursive-lock-held (*sets-inside-computations-lock*)
      (maphash #'(lambda (key count) (push (cons key count) result)) *sets-inside-computations*))
    (sort result #'> :key #'cdr)))

(defun clear-sets-inside-computations ()
  "Void.  Forget the counts."
  (glisp:with-recursive-lock-held (*sets-inside-computations-lock*)
    (clrhash *sets-inside-computations*))
  nil)

(defun %note-set-inside-computation% (operation object slot &optional (warn? t))
  "Called by set-slot!, restore-slot-default! and update! on every call.
When a cached computation is running on this thread, counts the call,
hands it to the hook and, unless WARN? is nil, warns as
*set-inside-computation-warnings* says.  Otherwise does nothing.
Returns NIL."
  (let ((computing *notify-cons*))
    (when (and computing (not *set-inside-computation-exempt?*))
      (let* ((computing-object (first computing))
             (computing-slot (let ((name (second computing)))
                               (if (symbolp name) (make-keyword (symbol-name name)) name)))
             (key (list operation (type-of object) slot
                        (type-of computing-object) computing-slot))
             (count (glisp:with-recursive-lock-held (*sets-inside-computations-lock*)
                      (incf (gethash key *sets-inside-computations* 0)))))
        (when *set-inside-computation-hook*
          (ignore-errors (funcall *set-inside-computation-hook*
                                  operation object slot computing-object computing-slot)))
        (when (and warn?
                   (case *set-inside-computation-warnings*
                     ((nil) nil)
                     (:first (= count 1))
                     (t t)))
          (warn 'set-inside-computation-warning
                :operation operation :object object :slot slot
                :computing-object computing-object :computing-slot computing-slot)))))
  nil)

(defparameter *bias-to-double-float?* nil 
  "Boolean. Indicates whether the following functions should always return double-floats: 




- `half`

- `twice`


.

Defaults to nil.
")


(in-package :gdl)

(defparameter *color-plist*
   (list
      :periwinkle "#aaaaff"
      :aqua "#00ffff"
      :aquamarine "#70db93"
      :aquamarine-medium "#32cd99"
      :black "#000000"
      :blue "#0000ff"
      :blue-cadet "#5f9f9f"
      :blue-corn-flower "#42426f"
      :blue-light "#c0d9d9"
      :blue-medium "#3232cd"
      :blue-midnight "#2f2f4f"
      :blue-midnight-new "#00009c"
      :blue-navy "#23238e"
      :blue-neon "#4d4dff"
      :blue-rich "#5959ab"
      :blue-sky "#3299cc"
      :blue-slate "#007fff"
      :blue-slate-dark "#6b238e"
      :blue-slate-medium "#7f00ff"
      :blue-steel "#236b8e"
      :blue-steel-light "#8f8fbd"
      :blue-violet "#9f5f9f"
      :brass "#b5a642"
      :bronze "#8c7853"
      :bronze-ii "#a67d3d"
      :brown "#a62a2a"
      :brown-dark "#5c4033"
      :chocolate-bakers "#5c3317"
      :chocolate-semi-sweet "#6b4226"
      :copper "#b87333"
      :copper-cool "#d98719"
      :coral "#ff7f00"
      :cyan "#00ffff"
      :feldspar "#d19275"
      :firebrick "#8e2323"
      :fuchsia "#ff00ff"
      :gold "#cd7f32"
      :gold-bright "#d9d919"
      :gold-old "#cfb53b"
      :goldenrod "#dbdb70"
      :goldenrod-medium "#eaeaae"
      :green "#008000"
      :green-copper "#527f76"
      :green-copper-dark "#4a766e"
      :green-dark "#2f4f2f"
      :green-forest "#238e23"
      :green-forest-medium "#6b8e23"
      :green-hunter "#215e21"
      :green-lime "#32cd32"
      :green-olive-dark "#4f4f2f"
      :green-pale "#8fbc8f"
      :green-sea "#238e68"
      :green-sea-medium "#426f42"
      :green-spring "#00ff7f"
      :green-spring-medium "#7fff00"
      :green-yellow "#93db70"
      :green-yellow2 "#99cc32"
      :gray "#808080"
      :grey "#c0c0c0"
      :grey-dim "#545454"
      :grey-light "#a8a8a8"
      :grey-light-very "#cdcdcd"
      :grey-slate-dark "#2f4f4f"
      :indigo "#480082"
      :khaki "#9f9f5f"
      :lime "#00ff00"
      :magenta "#ff00ff"
      :maroon "#800000"
      :navy "#000080"
      :olive "#808000"
      :orange "#ff7f00"
      :orange-mandarin "#e47833"
      :orchid "#db70db"
      :orchid-dark "#9932cd"
      :orchid-medium "#9370db"
      :pink "#bc8f8f"
      :pink-neon "#ff6ec7"
      :pink-spicy "#ff1cae"
      :plum "#eaadea"
      :purple "#800080"
      :purple-dark "#871f78"
      :quartz "#d9d9f3"
      :red "#ff0000"
      :red-indian "#4e2f2f"
      :red-orange "#ff2400"
      :red-violet "#cc3299"
      :red-violet-medium "#db7093"
      :rose-dusty "#856363"
      :salmon "#6f4242"
      :scarlet "#8c1717"
      :sienna "#8e6b23"
      :silver "#c0c0c0"
      :sky-summer "#38b0de"
      :tan "#db9370"
      :tan-dark "#97694f"
      :tan-new "#ebc79e"
      :teal "#008080"
      :thistle "#d8bfd8"
      :turquoise "#adeaea"
      :turquoise-dark "#7093db"
      :turquoise-medium "#70dbdb"
      :violet "#4f2f4f"
      :wheat "#d8d8bf"
      :white "#ffffff"
      :wood-dark "#855e42"
      :wood-light "#e9c2a6"
      :wood-medium "#a68064"
      :yellow "#ffff00"
      :steel-blue "#4682B4"
      :slate-gray "#708090"
      :olive-drab "#6B8E23"
      :dark-slate-blue "#483D8B"
      :sandy-brown "#F4A460"
      :dim-gray "#696969"
      :dark-olive-green "#556B2F"
      :cadet-blue "#5F9EA0"
      :light-slate-gray "#778899"
))




#+nil
(defparameter *color-plist*
    (list :periwinkle "#aaaaff"
          :aqua "#00ffff"
          :aquamarine "#70db93"
          :aquamarine-medium "#32cd99"
          :black "#000000"
          :blue "#0000ff"
          :blue-cadet "#5f9f9f"
          :blue-corn-flower "#42426f"
          :blue-light "#c0d9d9"
          :blue-medium "#3232cd"
          :blue-midnight "#2f2f4f"
          :blue-midnight-new "#00009c"
          :blue-navy "#23238e"
          :blue-neon "#4d4dff"
          :blue-rich "#5959ab"
          :blue-sky "#3299cc"
          :blue-slate "#007fff"
          :blue-slate-dark "#6b238e"
          :blue-slate-medium "#7f00ff"
          :blue-steel "#236b8e"
          :blue-steel-light "#8f8fbd"
          :blue-violet "#9f5f9f"
          :brass "#b5a642"
          :bronze "#8c7853"
          :bronze-ii "#a67d3d"
          :brown "#a62a2a"
          :brown-dark "#5c4033"
          :brown-dark-very "#5c4033"
          :chocolate-bakers "#5c3317"
          :chocolate-semi-sweet "#6b4226"
          :copper "#b87333"
          :copper-cool "#d98719"
          :coral "#ff7f00"
          :cyan "#00ffff"
          :feldspar "#d19275"
          :firebrick "#8e2323"
          :fuchsia "#ff00ff"
          :gold "#cd7f32"
          :gold-bright "#d9d919"
          :gold-old "#cfb53b"
          :goldenrod "#dbdb70"
          :goldenrod-medium "#eaeaae"
          :green "#008000"
          :green-copper "#527f76"
          :green-copper-dark "#4a766e"
          :green-dark "#2f4f2f"
          :green-forest "#238e23"
          :green-forest-medium "#6b8e23"
          :green-hunter "#215e21"
          :green-lime "#32cd32"
          :green-olive-dark "#4f4f2f"
          :green-pale "#8fbc8f"
          :green-sea "#238e68"
          :green-sea-medium "#426f42"
          :green-spring "#00ff7f"
          :green-spring-medium "#7fff00"
          :green-yellow "#93db70"
          :green-yellow2 "#99cc32"
          :gray "#808080"
          :grey "#c0c0c0"
          :grey-dim "#545454"
          :grey-light "#a8a8a8"
          :grey-light-very "#cdcdcd"
          :grey-slate-dark "#2f4f4f"
	  :indigo "#480082"
          :khaki "#9f9f5f"
          :lime "#00ff00"
          :magenta "#ff00ff"
          :maroon "#800000"
          :navy "#000080"
          :olive "#808000"
          :orange "#ff7f00"
          :orange-mandarian "#e47833"
          :orange-mandarin "#e47833"
          :orchid "#db70db"
          :orchid-dark "#9932cd"
          :orchid-medium "#9370db"
          :pink "#bc8f8f"
          :pink-neon "#ff6ec7"
          :pink-spicy "#ff1cae"
          :plum "#eaadea"
          :purple "#800080"
          :purple-dark "#871f78"
          :quartz "#d9d9f3"
          :red "#ff0000"
          :red-indian "#4e2f2f"
          :red-orange "#ff2400"
          :red-violet "#cc3299"
          :red-violet-medium "#db7093"
          :rose-dusty "#856363"
          :salmon "#6f4242"
          :scarlet "#8c1717"
          :sienna "#8e6b23"
          :silver "#c0c0c0"
          :sky-summer "#38b0de"
          :tan "#db9370"
          :tan-dark "#97694f"
          :tan-new "#ebc79e"
          :teal "#008080"
          :thistle "#d8bfd8"
          :turquoise "#adeaea"
          :turquoise-dark "#7093db"
          :turquoise-medium "#70dbdb"
          :violet "#4f2f4f"
          :wheat "#d8d8bf"
          :white "#ffffff"
          :wood-dark "#855e42"
          :wood-light "#e9c2a6"
          :wood-medium "#a68064"
          :yellow "#ffff00")
  
  "Plist. Maps color name keywords to string containing HTML-style hex RGB color value,
e.g. \"#FFFFFF\" for pure white.")



(defun color-compare (color1 color2)
  (let ((r1 (glisp:hex-string-to-integer (subseq color1 1 3)))
        (r2 (glisp:hex-string-to-integer (subseq color2 1 3)))
        (g1 (glisp:hex-string-to-integer (subseq color1 3 5)))
        (g2 (glisp:hex-string-to-integer (subseq color2 3 5)))
        (b1 (glisp:hex-string-to-integer (subseq color1 5 7)))
        (b2 (glisp:hex-string-to-integer (subseq color2 5 7))))
    (< (+ r1 g1 b1) (+ r2 g2 b2))))

(defparameter *color-plist-sorted*
    (let ((names (plist-keys *color-plist*))
          (hexes (plist-values *color-plist*)))
      (let* ((pairs (mapcar #'list names hexes))
             (sorted-pairs (sort pairs #'color-compare :key #'second)))
        (mapcan #'identity sorted-pairs))))


(defparameter *color-table* 
    (let ((ht (make-hash-table)))
      (mapc #'(lambda(key val)
                (setf (gethash key ht) val)) (plist-keys *color-plist-sorted*) (plist-values *color-plist-sorted*)) ht)
  "Hash Table. Built from the `*color-plist*`, this hash table is keyed on the same keys.")



(defparameter *paper-size-plist*
    (list :letter (list :verbose-name "Letter (8.5x11)"
                        :width 612 :height 792)
          :letter-landscape (list :verbose-name "Letter Landscape (11x8.5)"
                        :width 792 :height 612)
          :tabloid (list :verbose-name "Tabloid (11x17)"
                         :width 792 :height 1224)
          :ledger  (list :verbose-name "Ledger (17x11)"
                         :width 1224 :height 792)
          :legal   (list :verbose-name "Legal (8.5x14)"
                         :width 612 :height 1008)
          :legal-landscape   (list :verbose-name "Legal Landscape (14x8.5)"
                                   :width 1008 :height 612)
          :executive (list :verbose-name "Exec. (7.5x10)"
                           :width 540 :height 720)
          :a3  (list :verbose-name "A3 (11.69x16.53)"
                     :width 841.68 :length 1190.16)
          :a4 (list :verbose-name "A4 (8.26x11.69)"
                    :width 594.72 :height 841.68)
          :a5 (list :verbose-name "A5 (5.83x8.26)"
                    :width 419.76 :height 594.72)
          :b4 (list :verbose-name "B4 (9.83x13.93)"
                    :width 707.76 :height 1001.96)
          :b5 (list :verbose-name "B5 (7.17x10.12)"
                    :width 516.24 :height 728.64)))

(defparameter *paper-size-table*
    (let ((ht (make-hash-table)))
      (mapc #'(lambda(key val)
                (setf (gethash key ht) val)) 
            (plist-keys *paper-size-plist*) 
            (plist-values *paper-size-plist*)) ht))



(defun div (&rest nums)
  "Floating-point number. Divides using rational division and converts the result (which may be a pure rational number) 
to a floating-point number.

:arguments (numerator \"Number.\"
            denominator \"Number.\")

:&optional (more-denominators \"(&rest). More numbers to divide by.\")"
  (to-double-float
   (case (length nums)
     (1 (/ (first nums)))
     (2 (/ (first nums) (second nums)))
     (otherwise (/ (apply #'div (butlast nums)) (lastcar nums))))))

(defparameter *rgb-cube-colors*
    (let ((colors (list "FF" "CC" "99" "66" "33" "00")) result)
      (dolist (red colors (coerce (nreverse result) 'vector))
        (dolist (green colors)
          (dolist (blue colors)
            (push (format nil "#~a~a~a" red green blue) result))))))


(defun rgb-cube-colors (&key (components (list "FF" "CC" "99" "66" "33" "00")))
  (let (result)
    (dolist (red components (coerce (nreverse result) 'vector))
      (dolist (green components)
        (dolist (blue components)
          (push (format nil "#~a~a~a" red green blue) result))))))


(defparameter *color-table-decimal*
    (let ((ht (make-hash-table :test #'equalp)))
      (mapc #'(lambda(key val)
                (setf (gethash key ht) (list (to-single-float (div (glisp:hex-string-to-integer (subseq val 1 3)) 255))
                                             (to-single-float (div (glisp:hex-string-to-integer (subseq val 3 5)) 255))
                                             (to-single-float (div (glisp:hex-string-to-integer (subseq val 5 7)) 255)))))
            (plist-keys *color-plist-sorted*) (plist-values *color-plist-sorted*))
      
      (mapc #'(lambda(key)
                (setf (gethash key ht) (list (to-single-float (div (glisp:hex-string-to-integer (subseq key 1 3)) 255))
                                             (to-single-float (div (glisp:hex-string-to-integer (subseq key 3 5)) 255))
                                             (to-single-float (div (glisp:hex-string-to-integer (subseq key 5 7)) 255)))))
            (coerce *rgb-cube-colors* 'list))
      ht)
  "Hash table. Same as `*color-table*` except the results are returned as a list of three 
decimal integers (for Red, Green, Blue) in the range of 0-254.")


(defparameter *display-controls* nil)

(defparameter *eager-setting-enabled?* nil)

(defparameter *leaf-resets* nil)

(defparameter *ensure-lists-when-bashing?* nil
  "Boolean. Determines whether lists are enforced to stay as lists with set-slot-if-needed method of vanilla-mixin. Default is nil.")

(defparameter *out-of-bounds-sequence-reference-action* :error
  "Keyword symbol :warn, :error, or :silent. Determines what happens when you try to access
a member of a GDL sequence which is out of bounds. If :warn or :silent, an out-of-bounds
reference will simply return nil. If :error, it will throw an error as was the old behavior. 
Defaults to :error.")


(defparameter *remember-previous-slot-values?* nil
  "Boolean. Determines whether the system keeps track of previous slot values 
  (accessible with previous-value function) after bashings are done. Leave this
set to nil to improve memory performance.")

(defparameter *onclick-function* nil)


(defparameter *with-format-if-exists* :supersede
"keyword symbol. Establishes the default for the :if-exists
 format-slot of the base-format. If you want to change this default
 behavior, you can override this parameter globally or bind it
 dynamically. Alternatively you can specify a different value
 for :if-exists in the call to with-format. Valid keywords are the
 same as for Common Lisp open or with-open-file. Default
 is :supersede.
:example
<pre>

  (let ((*with-format-if-exists* :error))
    (with-format (x3d  \"/tmp/box.x3d\") 
      (write-the-object (make-instance 'box :length 100 :width 100 :height 100) cad-output)))

  (with-format (x3d \"/tmp/box.x3d\" :if-exists :error)
    (write-the-object (make-instance 'box :length 100 :width 100 :height 100) cad-output) 

</pre>
 "

)


(defparameter *with-format-if-does-not-exist* :create
"keyword symbol. Establishes the default for the :if-does-not-exist
 format-slot of the base-format. If you want to change this default
 behavior, you can override this parameter globally or bind it
 dynamically. Alternatively you can specify a different value
 for :if-does-not-exist in the call to with-format. Valid keywords are
 the same as for Common Lisp open or with-open-file. Default
 is :create.
:example
<pre>

  (let ((*with-format-if-does-not-exist* :error))
    (with-format (x3d  \"/tmp/box.x3d\") 
      (write-the-object (make-instance 'box :length 100 :width 100 :height 100) cad-output)))

  (with-format (x3d \"/tmp/box.x3d\" :if-does-not-exist :error)
    (write-the-object (make-instance 'box :length 100 :width 100 :height 100) cad-output) 

</pre>
 "
)

(defparameter *with-format-direction :output
"keyword symbol. Establishes the default for the :direction
 format-slot of the base-format. If you want to change this default
 behavior, you can override this parameter globally or bind it
 dynamically. Alternatively you can specify a different value
 for :direction in the call to with-format. Valid keywords are the
 same as for Common Lisp open or with-open-file. Default
 is :output. Normally this should not be changed in user code.")


;;
;; FLAG -- maybe need to add crlf-base-ef for Allegro Windows
;;
(defparameter *with-format-external-format* glisp:*external-text-format*
  "External-format. The default for the :external-format format-slot
  for the base format. Defaults to gdl::*external-text-format*.")

(defparameter *with-format-element-type* glisp:*text-element-type*)

;;
;; FLAG -- determine what this should really be, i.e. establish a glisp:*element-type-default*
;;
#+nil
(defparameter *with-format-element-type*
  #+allegro nil
  #+(and pdf-binary sbcl) :default
  #+(and pdf-binary (not sbcl)) '(unsigned-byte 8)
  #+(and (not pdf-binary) (not allegro)) 'base-char
  #-(or allegro sbcl ccl)
  (error "*with-format-element-type* needs a value for ~a.~%"
	 (lisp-implementation-type))
"Element-type. The default for the :element-type format-slot
  for the base format. Defaults to nil. Needs a better default.")

#+nil
(defparameter *with-format-element-type*
  #+allegro nil
  #+pdf-binary #+sbcl :default #+ccl '(unsigned-byte 8)
  #-pdf-binary 'base-char
  #-(or allegro sbcl ccl) (error "*with-format-element-type* needs a value for ~a.~%"
				 (lisp-implementation-type))
"Element-type. The default for the :element-type format-slot
  for the base format. Defaults to nil. Needs a better default.")

(defparameter *allow-nil-list-of-numbers?* nil "Boolean. If set to t, 
  allows list-of-numbers function to return nil instead of error
  when num1 is greater than num2 with positive increment or vice-versa. 
  Default is nil.")

(defparameter *track-object-lifecycles?* nil)
(defparameter *object-weak-hash* (glisp:make-weak-hash-table
				  :size 10000
				  :weakness :value))

