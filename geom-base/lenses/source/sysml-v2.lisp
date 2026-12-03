;;;; -*- coding: utf-8 -*-
;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
;;
;; A minimal SysML v2 textual subset: part and requirement definitions,
;; their attributes, and require-constraint inequalities, read in pure
;; Common Lisp, and the requirements judged against measured values.
;; Not an OpenUSD matter: it sits beside the USD reader (usd-read.lisp,
;; whose number reader it shares) because the OpenUSD digital-thread demo
;; (surf:sysml-v2-usd-demo) is its one user, and can move to a module of
;; its own without change.

(in-package :geom-base)

(defun %sysml-strip-line-comment (line)
  (let ((p (search "//" line)))
    (if p (subseq line 0 p) line)))

(defun %sysml-split-tokens (line)
  (let ((len (length line))
        (pos 0)
        (toks nil))
    (loop while (< pos len)
          do (let ((c (char line pos)))
               (cond
                 ((%ul-whitespace-p c) (incf pos))
                 ((find c "{};:=()")
                  (push (string c) toks)
                  (incf pos))
                 ((and (or (char= c #\<) (char= c #\>) (char= c #\!))
                       (< (1+ pos) len) (char= (char line (1+ pos)) #\=))
                  (push (subseq line pos (+ pos 2)) toks)
                  (incf pos 2))
                 ((find c "<>")
                  (push (string c) toks)
                  (incf pos))
                 ((char= c #\")
                  (let ((start (1+ pos)))
                    (incf pos)
                    (loop while (and (< pos len) (not (char= (char line pos) #\"))) do (incf pos))
                    (push (subseq line start pos) toks)
                    (when (< pos len) (incf pos))))
                 (t
                  (let ((start pos))
                    (loop while (and (< pos len)
                                     (not (%ul-whitespace-p (char line pos)))
                                     (not (find (char line pos) "{};:=()<>\"")))
                          do (incf pos))
                    (push (subseq line start pos) toks))))))
    (nreverse toks)))

(defun %sysml-parse-number-or-string (s)
  "The number S writes, or S itself when it writes none."
  (if (%ul-number-syntax s)
      (%ul-parse-number-string s)
      s))

(defun parse-sysml-v2-subset (text)
  "Parse a minimal SysML v2 textual model (package, part def, requirement def,
attribute declarations, and require constraint inequalities) in pure CL.
Returns a plist (:package name :parts (...) :requirements (...)).

The subset is read a line at a time: each declaration starts its own line
(as in *default-sysml-v2-bracket-spec* in surf), a `require constraint'
keeps its braces and inequality on that line, and only // comments are
understood.  Anything else on a line after its first declaration is not
read."
  (let ((pkg nil)
        (parts nil)
        (reqs nil)
        (mode nil)
        (cur-name nil)
        (cur-attrs nil)
        (cur-constraints nil)
        (cur-doc nil)
        (depth 0)
        (block-depth 0))
    (flet ((flush-block ()
             (cond
               ((eq mode :part)
                (push (list :name cur-name :doc cur-doc :attributes (nreverse cur-attrs)) parts))
               ((eq mode :requirement)
                (push (list :name cur-name :doc cur-doc
                            :attributes (nreverse cur-attrs)
                            :constraints (nreverse cur-constraints))
                      reqs)))
             (setq mode nil cur-name nil cur-attrs nil cur-constraints nil cur-doc nil)))
      (with-input-from-string (in text)
        (loop for raw-line = (read-line in nil nil)
              while raw-line
              do (let* ((clean (%sysml-strip-line-comment raw-line))
                        (toks (%sysml-split-tokens clean)))
                   (when toks
                     (cond
                       ((string= (first toks) "package")
                        (setq pkg (second toks)))
                       ((and (string= (first toks) "part") (equal (second toks) "def"))
                        (setq mode :part cur-name (third toks) block-depth (1+ depth)))
                       ((and (string= (first toks) "requirement") (equal (second toks) "def"))
                        (setq mode :requirement cur-name (third toks) block-depth (1+ depth)))
                       ((string= (first toks) "doc")
                        (setq cur-doc (second toks)))
                       ((and mode (string= (first toks) "attribute"))
                        ;; attribute name [: Type] = value ;
                        (let* ((aname (second toks))
                               (eq-pos (position "=" toks :test #'string=))
                               (val-tok (when (and eq-pos (< (1+ eq-pos) (length toks)))
                                          (nth (1+ eq-pos) toks))))
                          (when (and aname val-tok)
                            (push (cons aname (%sysml-parse-number-or-string val-tok)) cur-attrs))))
                       ((and (eq mode :requirement) (string= (first toks) "require"))
                        ;; require constraint { lhs op rhs }
                        (let ((lbr (position "{" toks :test #'string=)))
                          (when (and lbr (< (+ lbr 3) (length toks)))
                            (push (list :lhs (nth (+ lbr 1) toks)
                                        :op (nth (+ lbr 2) toks)
                                        :rhs (%sysml-parse-number-or-string (nth (+ lbr 3) toks)))
                                  cur-constraints)))))
                     (dolist (tk toks)
                       (cond ((string= tk "{") (incf depth))
                             ((string= tk "}")
                              (decf depth)
                              (when (and mode (< depth block-depth))
                                (flush-block))))))))))
    (list :package pkg :parts (nreverse parts) :requirements (nreverse reqs))))

(defun sysml-v2-evaluate-requirements (parsed-sysml measured-alist)
  "Evaluate all requirement constraints in PARSED-SYSML against MEASURED-ALIST
((metric-name . number) ...).  Returns a list of requirement evaluation plists
with :name, :status (\"PASS\" or \"FAIL\"), and :checks."
  (let ((results nil))
    (dolist (req (getf parsed-sysml :requirements) (nreverse results))
      (let* ((attrs (getf req :attributes))
             (all-pass t)
             (checks nil))
        (dolist (c (getf req :constraints))
          (let* ((lhs-name (getf c :lhs))
                 (op (getf c :op))
                 (rhs-raw (getf c :rhs))
                 (lhs-val (cdr (assoc lhs-name measured-alist :test #'string-equal)))
                 (rhs-val (if (numberp rhs-raw)
                              rhs-raw
                              (or (cdr (assoc rhs-raw attrs :test #'string-equal))
                                  (cdr (assoc rhs-raw measured-alist :test #'string-equal)))))
                 (ok (and (numberp lhs-val) (numberp rhs-val)
                          (cond
                            ((string= op "<=") (<= lhs-val rhs-val))
                            ((string= op "<")  (< lhs-val rhs-val))
                            ((string= op ">=") (>= lhs-val rhs-val))
                            ((string= op ">")  (> lhs-val rhs-val))
                            ((string= op "==") (< (abs (- lhs-val rhs-val)) 1d-9))
                            (t nil)))))
            (unless ok (setq all-pass nil))
            (push (list :lhs lhs-name :op op :rhs rhs-raw
                        :measured lhs-val :limit rhs-val
                        :margin (when (and (numberp lhs-val) (numberp rhs-val))
                                  (- rhs-val lhs-val))
                        :pass? ok)
                  checks)))
        (push (list :name (getf req :name)
                    :doc (getf req :doc)
                    :status (if all-pass "PASS" "FAIL")
                    :pass? all-pass
                    :checks (nreverse checks))
              results)))))
