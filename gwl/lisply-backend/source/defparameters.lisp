(in-package :gendl-lisply)

;;;; Lisply Protocol for Claude integration

;; This file contains functions to help define the Lisply Protocol
;; for Claude to interact with Gendl objects

(defvar *lisply-endpoint-prefix* "/lisply")
(defvar *lisply-eval-endpoint* "/lisp-eval")
(defvar *lisply-ping-endpoint* "/ping-lisp")

(defvar *lisply-secret* nil
  "A shared secret every /lisply endpoint requires, as the header
X-Lisply-Secret, when it is a non-empty string; a request without it, or
with another, is answered 403.  NIL: the environment is consulted on
each request (the endpoints are published when an image is built, the
secret arrives with the container) -- GENDL_LISPLY_SECRET, else the
first line of the file GENDL_LISPLY_SECRET_FILE names (re-read when the
file changes, so rotating it needs no restart).  None of these set, the
endpoints stay open as before -- fit only for a Lisp nobody else can
reach, since lisp-eval evaluates whatever it is sent.  Give the same
value to the MCP wrapper that calls this server.")

(defvar *lisply-secret-file-cache* nil
  "(path write-date secret) of the last secret file read.")

(defun %lisply-secret-from-file (path)
  "The first line of PATH, trimmed, or NIL; read again only when the
file's write date changes.  A missing or unreadable file is NIL."
  (let ((date (ignore-errors (file-write-date path))))
    (when date
      (let ((c *lisply-secret-file-cache*))
        (if (and c (equal (first c) path) (eql (second c) date))
            (third c)
            (let ((s (ignore-errors
                      (with-open-file (in path) (string-trim '(#\Space #\Tab #\Return #\Newline)
                                                             (or (read-line in nil) ""))))))
              (setq *lisply-secret-file-cache* (list path date s))
              s))))))

(defun lisply-secret ()
  "The secret the /lisply endpoints require now; NIL for none; :UNAVAILABLE
when GENDL_LISPLY_SECRET_FILE names a file that cannot be read or is
empty -- a secret was meant, so the endpoints stay CLOSED rather than
falling open when the file goes missing."
  (flet ((nonempty (s) (and (stringp s) (plusp (length s)) s)))
    (or (nonempty *lisply-secret*)
        (nonempty (ignore-errors (uiop:getenv "GENDL_LISPLY_SECRET")))
        (let ((f (nonempty (ignore-errors (uiop:getenv "GENDL_LISPLY_SECRET_FILE")))))
          (and f (or (nonempty (%lisply-secret-from-file f)) :unavailable))))))
