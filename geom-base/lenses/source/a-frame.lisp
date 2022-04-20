;;
;; Copyright 2022 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (GDL).
;;
;; This source file contains free software: you can redistribute it
;; and/or modify it under the terms of the GNU Affero General Public
;; License as published by the Free Software Foundation, either
;; version 3 of the License, or (at your option) any later version.
;; 
;; This source file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;; 
;; You should have received a copy of the GNU Affero General Public
;; License along with this source file.  If not, see
;; <http://www.gnu.org/licenses/>.
;; 

(in-package :geom-base)

(define-format a-frame (base-format))

(defparameter *onclick* nil)

(define-lens (a-frame base-drawing)()
  :output-functions
  ((cad-output
    ()
    (cl-who:with-html-output (*stream* nil)
      (let ((background (lookup-color (the background-color))))
        (declare (ignore background))
        ;; set skycolor based on this background
	   (mapc #'(lambda(view)
		     (let ((object-roots
                             (ensure-list
                              (the-object view object-roots)))
			   (objects
                             (ensure-list
                              (the-object view  objects))))
		       (when *debug?* (print-variables
                                       object-roots objects))
		       (mapc #'(lambda(root)
                                 (write-the-object
                                  root cad-output-tree))
                             object-roots)
		       (mapc #'(lambda(leaf)
                                 (write-the-object leaf
                                                   cad-output))
                             objects)))
		 (the views)))))))

(define-lens (a-frame base-object)()
  :output-functions
  ((cad-output
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      (write-the shape)))
   
   (cad-output-tree
    (&key (from-root? t))
    (cl-who:with-html-output (*stream* nil :indent nil)
      (let ((children (the children))
            (center (if from-root? (the center)
                        (the local-center*)))
            (orientation (if from-root? (the orientation*)
                             (the local-orientation*))))
        (let ((rotation (quaternion-to-rotation
                         (matrix-to-quaternion orientation)))
              (x (get-x center)) (y (get-y center))
              (z (get-z center)))
          
          (declare (ignore rotation))

          (cl-who:htm
           ((:a-box :position (format nil "~a ~a ~a" x y z))
            (if children
                (mapc
                 #'(lambda(child)
                     (write-the-object
                      child
                      (cad-output-tree :from-root? nil)))
                 (the children))
                (write-the cad-output))))))))))

(define-lens (a-frame t)()
  :output-functions
  ((cad-output ())
   (cad-output-tree ())))


(define-lens (a-frame box)()
  :output-functions
  ((shape
    ()
    (cl-who:with-html-output (*stream* nil :indent nil)
      ((:a-box 
        :width (number-round (the width) 5)
        :depth (number-round (the length) 5)
        :height (number-round (the height) 5)
        :color (lookup-color (getf (the display-controls)
                                   :color) :format :hex)))
      ))))














