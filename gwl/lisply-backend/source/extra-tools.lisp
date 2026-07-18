(in-package :gendl-lisply)

;;;; Optional additional Lisply tools (beyond the baseline ping_lisp
;;;; and lisp_eval).
;;;;
;;;; A Lisply backend may advertise extra tools in its
;;;; /lisply/tools/list response. The lisply-mcp wrapper forwards
;;;; calls to tools it does not natively handle to POST
;;;; /lisply/tools/call with body {"name": ..., "arguments": {...}}.
;;;; Handlers return a list of MCP content blocks (alists to be
;;;; JSON-encoded), e.g.:
;;;;   '((("type" . "image") ("data" . <base64>) ("mimeType" . "image/png")))
;;;; This mechanism is optional and backend-specific; it is not part
;;;; of the baseline Lisply protocol.

(defvar *extra-tools* nil
  "Alist of (tool-name-string . (tool-def . handler)). See
REGISTER-LISPLY-TOOL.")

(defun register-lisply-tool (name tool-def handler)
  "Register or replace an extra Lisply tool. NAME is a string,
TOOL-DEF an alist as produced by MAKE-TOOL-DEF, HANDLER a function
of one argument: the decoded JSON arguments alist (keyword keys as
produced by cl-json, e.g. :EXPRESSION). HANDLER returns a list of
MCP content-block alists."
  (setq *extra-tools*
        (cons (cons name (cons tool-def handler))
              (remove name *extra-tools* :key #'first :test #'string=)))
  name)

(defun extra-tool-defs ()
  "Tool definitions of registered extra tools, in registration order,
for inclusion in the /lisply/tools/list response."
  (mapcar #'(lambda (entry) (car (rest entry))) (reverse *extra-tools*)))

(defun call-extra-tool (name arguments)
  "Dispatch tool NAME with ARGUMENTS. Returns (values content-list
error-p) where content-list is a list of MCP content-block alists."
  (let ((entry (assoc name *extra-tools* :test #'string=)))
    (if (null entry)
        (values (list `(("type" . "text")
                        ("text" . ,(format nil "Unknown tool: ~s" name))))
                t)
        (handler-case
            (values (funcall (rest (rest entry)) arguments) nil)
          (error (condition)
            (values (list `(("type" . "text")
                            ("text" . ,(format nil "Error in tool ~a: ~a"
                                                 name condition))))
                    t))))))
