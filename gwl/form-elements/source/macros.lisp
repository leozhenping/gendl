;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :gwl)

(defmacro with-expanded-html-output ((var &key stream prologue) &body body)
  (let ((new-body
          (mapcar #'(lambda(form)
                      (cond ((and (listp form)
                                  (listp (first form))
                                  (member (first (first form)) '(:input :select :textarea :button)))
                             (cons (append (first form)
                                           `(:disabled 
                                             (if (the disabled?) t nil)
                                             ;;
                                             ;; The new HTML5 stuff:
                                             ;;
                                             :placeholder (the placeholder)
					     :autocomplte (the autocomplete)
                                             :class (the class)
                                             :readonly (if (the readonly?) t nil)
                                             :ismap (if (the ismap?) t nil)
                                             :size  (the size)
                                             :maxlength (the maxlength)
                                             :src (the src)
                                             :alt (the alt)
                                             :usemap (the usemap)
                                             :tabindex (the tabindex)
                                             :accesskey (the accesskey)
                                             :onfocus (the onfocus)
                                             :onblur (the onblur)
                                             :onselect (the onselect)
                                             :onchange (the onchange)
                                             :ondblclick (the ondblclick)
                                             :onclick (the onclick)
                                             :onmousedown (the onmousedown)
                                             :onmouseup (the onmouseup)
                                             :onmouseover (the onmouseover)
                                             :onmousemove (the onmousemove)
                                             :onmouseout (the onmouseout)
                                             :onkeypress (the onkeypress)
                                             :onkeydown (the onkeydown)
                                             :onkeyup (the onkeyup)
                                             :accept (the accept)
                                             :lang (the lang)
                                             :title (the title)
                                             :style (the style)
                                             :align (the align)))
                                   (rest form)))
                            (t form))) body)))
    `(with-html-output (,var ,stream :prologue ,prologue :indent :indent)
       ,@new-body)))
  
