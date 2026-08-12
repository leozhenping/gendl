;; Copyright (C) 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

(in-package :com.genworks.dom-latex)

(defun remove-keys (keys plist)
  (let ((list (copy-list plist)))
    (dolist (key keys list) (remf list key))))



#+nil
(defun replace-substring (string old new)
  (let ((position (search old string)))
    (if position
	(string-append 
	 (subseq string 0 position) new
	 (replace-substring (subseq string (+ position (length old))) old new))
      string)))

(defun escape-string (string)
  (replace-substring
   (replace-substring
    (replace-substring
     (replace-substring 
      (replace-substring
       (replace-substring string "#" "\\#") "$" "\\$") "_" "\\_") "^" "hat-") "&" "\\&") "%" "\\%"))

