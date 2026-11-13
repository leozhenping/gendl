;; Copyright © 2026 Genworks International
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.  Distributed WITHOUT
;; ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.

;;
;; sexp-agent: a language model that works an application through its
;; own Lisp API, safely.  An application that can be driven by
;; evaluating s-expressions -- a package of operations, each a function
;; of literal arguments -- gives a visitor a prompt box: the visitor
;; says what they want in words, the model answers with forms, and the
;; forms run.  What runs is never arbitrary Lisp: run-forms admits only
;; the agent's operators, called with literal arguments (numbers,
;; strings, keywords, T, NIL and lists of those), read with no
;; read-time evaluation.  The same door serves a program or a person
;; typing forms, and the application's reference document doubles as
;; the model's instructions.
;;
;; One agent per application:
;;
;;   (defvar *agent*
;;     (sexp-agent:make-agent :name "Stratum" :package :stratum-api
;;                            :operators stratum-api:*prompt-operators*
;;                            :reference #'api-reference))
;;
;; then (sexp-agent:ask *agent* "warm it up" :state-text (describe ...)
;; :image-png octets :session-id id :history turns) answers a plist
;; (:reply prose :forms strings :results (...) :ok boolean :usage
;; (:input n :output n) :assistant text).  With :looks n and :picture-of
;; (a function of a form's value answering PNG octets and a caption
;; when the value is a picture), an operation can show the model
;; something: the picture goes back with its caption and the model
;; answers again, so it can look closer before it acts and check what
;; it did.  The model is reached at the
;; agent's messages-url: a key-holding gate (cyclops :llm-gate) in
;; production, which pins the model and keeps the budgets, or the API
;; itself with a key file on a trusted development ship.  A gate may
;; offer a menu of models to switch among: (gate-models messages-url
;; :wallet id) reads it.  Uses only
;; AllegroServe's client, yason and cl-base64, so it loads cold
;; anywhere gwl does, and as a single file into an older image.
;;

(gwl:define-package :sexp-agent
    (:export #:agent #:make-agent #:agent-name #:agent-reference #:agent-rules
             #:agent-operators #:agent-package #:agent-messages-url #:agent-model
             #:agent-effort #:agent-max-tokens #:agent-session-header
             #:agent-api-key-file #:agent-call-seconds #:*max-picture-characters*
             #:form-error #:form-error-form #:read-forms #:literal #:check-form
             #:run-forms #:form-string #:parse-forms #:reference-text #:system-text
             #:octets-to-base64 #:post-json #:api-key #:call #:reply-text #:ask
             #:gate-models))

(in-package :sexp-agent)

(defstruct (agent (:constructor make-agent (&key (name "This application") reference rules
                                                 operators package
                                                 (messages-url "https://api.anthropic.com/v1/messages")
                                                 (model "claude-opus-5-5") (effort "medium")
                                                 (max-tokens 8000)
                                                 (session-header "X-Prompt-Lab-Session")
                                                 api-key-file (call-seconds 180))))
  "One application's agent.  NAME is what the rules call it; REFERENCE
the API document the model reads, a string or a function of no
arguments returning one; RULES the instructions after it (nil: the
default rules); OPERATORS the symbols run-forms admits; PACKAGE where
forms are read; MESSAGES-URL where requests go (a gate, or the API);
MODEL, EFFORT and MAX-TOKENS the request's; SESSION-HEADER the header
carrying the session id to a gate; API-KEY-FILE a one-line key file for
direct calls (nil behind a gate); CALL-SECONDS how long one call may
take."
  name reference rules operators package messages-url model effort max-tokens
  session-header api-key-file call-seconds)

;;; The sandbox.

(define-condition form-error (error)
  ((form :initarg :form :reader form-error-form)
   (text :initarg :text :reader form-error-text))
  (:report (lambda (c s) (write-string (form-error-text c) s))))

(defun read-forms (agent text)
  "The forms in TEXT, read in AGENT's package with no read-time
evaluation."
  (let ((*package* (or (find-package (agent-package agent))
                       (error "No package ~a." (agent-package agent))))
        (*read-eval* nil))
    (with-input-from-string (in text)
      (loop for form = (read in nil :eof)
            until (eq form :eof)
            collect form))))

(defun literal (x)
  "X as data.  Numbers, strings, characters, keywords, T and NIL are
themselves; (quote y) is y; a proper list is the list of its elements
as literals.  Anything else -- a symbol, so a variable or a call -- is
refused."
  (cond ((or (numberp x) (stringp x) (characterp x) (keywordp x) (eq x t) (null x)) x)
        ((and (consp x) (eq (car x) 'quote) (consp (cdr x)) (null (cddr x))) (second x))
        ((and (consp x) (listp (cdr x)) (null (cdr (last x)))) (mapcar #'literal x))
        (t (error "~s is not a literal; only numbers, strings, keywords, T, NIL and lists of those are allowed as arguments." x))))

(defun check-form (agent form)
  "FORM's operator and its arguments as literals: (values operator
args), or a form-error."
  (unless (and (consp form) (symbolp (car form)) (listp (cdr form)) (null (cdr (last form))))
    (error 'form-error :form form :text (format nil "~s is not a call of an operation." form)))
  (unless (member (car form) (agent-operators agent))
    (error 'form-error :form form
                       :text (format nil "~a is not an operation of ~a." (car form) (agent-name agent))))
  (unless (fboundp (car form))
    (error 'form-error :form form :text (format nil "~a is not defined." (car form))))
  (handler-case (values (car form) (mapcar #'literal (cdr form)))
    (error (e) (error 'form-error :form form :text (princ-to-string e)))))

(defun run-forms (agent forms &key (stop-on-error t))
  "FORMS -- a list, or a string to read -- applied in order, each a
call of one of AGENT's operators with literal arguments.  Values: a
list of (:form f :ok t :value v) or (:form f :ok nil :error text), one
per form run, and whether every one passed.  With STOP-ON-ERROR the
first failure is the last form run."
  (let ((forms (if (stringp forms)
                   (handler-case (read-forms agent forms)
                     (error (e)
                       (return-from run-forms
                         (values (list (list :form forms :ok nil
                                             :error (format nil "The forms could not be read: ~a" e)))
                                 nil))))
                   forms))
        (results '())
        (all-ok t))
    (dolist (form forms)
      (let ((result (handler-case
                        (multiple-value-bind (op args) (check-form agent form)
                          (list :form form :ok t :value (apply (symbol-function op) args)))
                      ;; serious-condition: heap exhausted is no ERROR, and
                      ;; it must not take the results of the forms before it
                      (serious-condition (e)
                        (setf all-ok nil)
                        (list :form form :ok nil
                              :error (if (typep e 'storage-condition)
                                         "There is not enough memory for this operation."
                                         (princ-to-string e)))))))
        (push result results)
        (when (and stop-on-error (not (getf result :ok))) (return))))
    (values (nreverse results) all-ok)))

(defun form-string (agent form)
  "FORM printed as the model and the visitor read it: in AGENT's
package, lower case."
  (let ((*package* (or (find-package (agent-package agent)) *package*))
        (*print-case* :downcase)
        (*print-pretty* nil)
        (*print-readably* nil))
    (prin1-to-string form)))

;;; The reply: prose and a block of forms.

(defun parse-forms (text)
  "The code of the ```lisp blocks in TEXT (any fenced block, when none
is marked lisp), and the prose outside them: (values code prose).
With no block at all, TEXT is the code and the prose is empty."
  (let ((code '()) (prose '()) (start 0))
    (loop
      (let ((open (search "```" text :start2 start)))
        (unless open
          (push (subseq text start) prose)
          (return))
        (push (subseq text start open) prose)
        (let* ((line-end (or (position #\Newline text :start open) (length text)))
               (close (search "```" text :start2 line-end)))
          (unless close
            (push (subseq text line-end) code)
            (return))
          (push (subseq text line-end close) code)
          (setf start (min (length text) (+ close 3))))))
    (let ((code (format nil "~{~a~^~%~}" (nreverse code)))
          (prose (string-trim '(#\Space #\Newline #\Return #\Tab)
                              (format nil "~{~a~}" (nreverse prose)))))
      (if (string= code "")
          (values text "")
          (values code prose)))))

;;; The request.

(defun reference-text (agent)
  (let ((reference (agent-reference agent)))
    (if (functionp reference) (funcall reference) (or reference ""))))

(defun default-rules (agent)
  (format nil "You drive ~a through the operations above on behalf of a person who says in words what they want done.  Reply with one short sentence saying what you will do, then exactly one fenced code block marked lisp holding the forms to evaluate, in order, and nothing after it.  Use only the operations documented above, with literal arguments: numbers, strings, keywords, t, nil and lists of those; no variables, no other functions, no comments inside the block.  When the request cannot be done with these operations, say so in the sentence and give an empty block.  A message describing the current state, and often a picture of it, comes with each request; a request that follows another continues from the state as it now is.  When an operation shows you a picture, end your block with it: the forms up to it run, the picture arrives in the next message, and you answer again in the same form with the forms that remain."
          (agent-name agent)))

(defun system-text (agent)
  (format nil "~a~%~%~a" (reference-text agent) (or (agent-rules agent) (default-rules agent))))

(defun h (&rest keys-and-values)
  (let ((table (make-hash-table :test 'equal)))
    (loop for (k v) on keys-and-values by #'cddr do (setf (gethash k table) v))
    table))

(defun text-block (text) (h "type" "text" "text" text))

(defun image-block (png-octets)
  (h "type" "image"
     "source" (h "type" "base64" "media_type" "image/png" "data" (octets-to-base64 png-octets))))

(defun user-message (text &optional images)
  "A user turn: IMAGES, PNG octets or a list of them, then TEXT."
  (h "role" "user"
     "content" (append (mapcar #'image-block (if (listp images) images (list images)))
                       (list (text-block text)))))

(defun assistant-message (text) (h "role" "assistant" "content" text))

(defparameter *max-picture-characters* 10000000
  "How much base64 of pictures one request may carry.  Every picture of
a prompt goes again on each of its rounds, and a gate refuses a body
past its own limit (12,000,000 characters at the time of writing).")

(defun trimmed-pictures (messages)
  "MESSAGES with their oldest pictures replaced by a line saying so, once
the pictures together pass *max-picture-characters*.  The newest picture
always stays."
  (let ((room *max-picture-characters*)
        (newest? t))
    (flet ((kept (block)
             (if (equal (gethash "type" block) "image")
                 (let ((size (length (gethash "data" (gethash "source" block)))))
                   (cond ((or newest? (<= size room))
                          (setf newest? nil)
                          (decf room size)
                          block)
                         (t (setf room 0)
                            (text-block "(A picture shown here earlier was left out to keep this request within its limit.  Ask for it again if you still need it.)"))))
                 block)))
      (dolist (message (reverse messages) messages)
        (let ((content (gethash "content" message)))
          (when (consp content)
            (setf (gethash "content" message)
                  (reverse (mapcar #'kept (reverse content))))))))))

(defun request-json (agent messages)
  (yason:with-output-to-string* ()
    (yason:encode
     (h "model" (agent-model agent)
        "max_tokens" (agent-max-tokens agent)
        "output_config" (h "effort" (agent-effort agent))
        "system" (list (h "type" "text" "text" (system-text agent)
                          "cache_control" (h "type" "ephemeral")))
        "messages" messages))))

(defun octets-to-base64 (octets)
  "OCTETS as a base64 string, on one line.  Not named base64-encode: the
package inherits that symbol from AllegroServe, whose client encodes
:basic-authorization with it, and a definition here replaced aserve's
string version with this octet one (every do-http-request with
:basic-authorization then crashed, 2026-11-11)."
  (cl-base64:usb8-array-to-base64-string
   (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun api-key (agent)
  "The key from the agent's key file, or nil: no file, an empty one or
one this room may not read all mean no key here (a gate adds it)."
  (let ((file (agent-api-key-file agent)))
    (when file
      (let ((path (probe-file file)))
        (when path
          (let ((line (ignore-errors
                       (with-open-file (in path)
                         (string-trim '(#\Space #\Tab #\Newline #\Return)
                                      (or (read-line in nil "") ""))))))
            (and line (plusp (length line)) line)))))))

(defun utf-8-octets (string)
  "STRING as UTF-8 octets: what goes on the wire.  A string handed to
the AllegroServe client goes out as Latin-1, and a prompt's em dash or
accent is refused or wrong."
  #+allegro (excl:string-to-octets string :external-format :utf-8 :null-terminate nil)
  #-allegro (babel:string-to-octets string :encoding :utf-8))

(defun post-json (url body &key headers (seconds 180))
  "POST BODY (a string, sent as UTF-8) to URL with HEADERS (an alist
of name and value) through glisp:http-request, in process; (values
status text), a refusal's body included.  A gate over plain http is
the production case; a direct https call to the API wants Dexador in
the image, which sends the server's name in the handshake."
  (multiple-value-bind (text status)
      (glisp:http-request url :method :post :headers headers
                              :content (utf-8-octets body) :content-type "application/json; charset=utf-8"
                              :connect-timeout 10 :read-timeout seconds)
    (values status (or text ""))))

(defun call (agent messages &key session-id)
  "One Messages call with MESSAGES; (values response status), the
response parsed, or an error naming what the server said."
  (let ((key (api-key agent)))
    (multiple-value-bind (status text)
        (post-json (agent-messages-url agent) (request-json agent (trimmed-pictures messages))
                   :headers (append (list (cons "anthropic-version" "2023-06-01"))
                                    (when key (list (cons "x-api-key" key)))
                                    (when session-id
                                      (list (cons (agent-session-header agent) session-id))))
                   :seconds (agent-call-seconds agent))
      (let ((response (handler-case (yason:parse text)
                        (error ()
                          (error "The model's server answered ~a with a body that is not JSON: ~a"
                                 status (subseq text 0 (min 200 (length text))))))))
        (unless (eql status 200)
          (let ((err (and (hash-table-p response) (gethash "error" response))))
            (error "The model's server answered ~a: ~a" status
                   (or (and (hash-table-p err) (gethash "message" err)) text))))
        (values response status)))))

;;; The model menu a gate offers.  A gate (cyclops :llm-gate) may let a
;;; program switch among several models -- each routed to its own server,
;;; priced on its own, some offered only to some standings -- and answers
;;; the menu at <messages-url>/models.  An application's model switch reads
;;; it here, so every application behind a gate offers the same menu the
;;; same way; the model chosen is then the agent's model (or the request's).

(defvar *gate-models* (make-hash-table :test #'equal)
  "(url . wallet) -> (universal time . (models default)).")

(defvar *gate-models-lock* (bt:make-lock "sexp-agent gate models"))

(defun gate-models (messages-url &key wallet (wallet-header "X-LLM-Gate-Wallet") (seconds 60))
  "The model menu the gate at MESSAGES-URL offers: a list of plists (:id
:label :house :standings :available :allowed :past-allowance :prices),
:allowed for WALLET (sent in WALLET-HEADER) when one is named,
:past-allowance true for a model the gate serves once a key's AI allowance
is used, :prices a plist (:input :output :cache-read :cache-write) per
million tokens, or nil from an older gate; the default model's id as the second
value.  NIL when there is no menu door -- an older gate, or the API
itself -- or it cannot be reached.  Asked at most once in SECONDS for each
url and wallet, an answer of none kept as long."
  (let* ((key (cons messages-url wallet))
         (now (get-universal-time))
         (kept (bt:with-lock-held (*gate-models-lock*) (gethash key *gate-models*))))
    (if (and kept (< (- now (car kept)) seconds))
        (values-list (cdr kept))
        (let ((answer
                (ignore-errors
                 (multiple-value-bind (status text)
                     (post-json (format nil "~a/models" (string-right-trim "/" messages-url)) "{}"
                                :headers (when wallet (list (cons wallet-header wallet)))
                                :seconds 10)
                   (let* ((json (and (eql status 200) (yason:parse text)))
                          (models (and (hash-table-p json) (gethash "models" json))))
                     (when (listp models)
                       (list (loop for m in models
                                   when (and (hash-table-p m) (stringp (gethash "id" m)))
                                     collect (list :id (gethash "id" m)
                                                   :label (or (gethash "label" m) (gethash "id" m))
                                                   :house (and (gethash "house" m) t)
                                                   :standings (gethash "standings" m)
                                                   :available (and (gethash "available" m) t)
                                                   :allowed (and (gethash "allowed" m) t)
                                                   :past-allowance (and (gethash "past_allowance" m) t)
                                                   :prices (let ((p (gethash "prices" m)))
                                                             (and (hash-table-p p)
                                                                  (list :input (gethash "input" p)
                                                                        :output (gethash "output" p)
                                                                        :cache-read (gethash "cache_read" p)
                                                                        :cache-write (gethash "cache_write" p))))))
                             (gethash "default" json))))))))
          (bt:with-lock-held (*gate-models-lock*)
            (setf (gethash key *gate-models*) (cons now answer)))
          (values-list answer)))))

(defun reply-text (response)
  "The text blocks of RESPONSE joined; thinking blocks are left out."
  (format nil "~{~a~}"
          (loop for block in (gethash "content" response)
                when (and (hash-table-p block) (equal (gethash "type" block) "text"))
                  collect (gethash "text" block))))

(defun usage (response)
  (let ((usage (gethash "usage" response)))
    (and (hash-table-p usage)
         (list :input (or (gethash "input_tokens" usage) 0)
               :output (or (gethash "output_tokens" usage) 0)))))

(defun add-usage (a b)
  (list :input (+ (getf a :input 0) (getf b :input 0))
        :output (+ (getf a :output 0) (getf b :output 0))))

(defun result-plist (agent results)
  (mapcar (lambda (r)
            (list :form (form-string agent (getf r :form)) :ok (getf r :ok)
                  :value (getf r :value) :error (getf r :error)))
          results))

(defun pictures-shown (results picture-of)
  "(values results pictures): RESULTS with each value that PICTURE-OF
knows as a picture replaced by its caption, and those pictures, a list
of (png . caption) in order."
  (let ((pictures '()))
    (values (mapcar (lambda (r)
                      (multiple-value-bind (png caption)
                          (if (and picture-of (getf r :ok))
                              (funcall picture-of (getf r :value))
                              (values nil nil))
                        (cond (png (push (cons png caption) pictures)
                                   (list :form (getf r :form) :ok t :value (or caption "a picture")))
                              (t r))))
                    results)
            (nreverse pictures))))

(defun follow-up-text (agent failed pictures looks)
  "What the model is told after a round of its forms: the FAILED
result, if any; the PICTURES it asked for, (png . caption) each; and
how many more times it may look (LOOKS)."
  (with-output-to-string (out)
    (when failed
      (format out "The form ~a failed: ~a~%The forms before it ran.~%"
              (if (stringp (getf failed :form)) (getf failed :form) (form-string agent (getf failed :form)))
              (getf failed :error)))
    (when pictures
      (format out "~:[Here is the picture you asked for~;Here are the pictures you asked for, in order~].  ~
                   Your forms up to ~:*~:[it~;the last of them~] ran.~%"
              (rest pictures))
      (loop for (nil . caption) in pictures
            for n from 1
            do (format out "Picture ~d: ~a~%" n (or caption "no caption")))
      (format out "~[Do not ask for another picture in this request.~;You may ask for one more picture in this request.~:;You may ask for ~:*~d more pictures in this request.~]~%"
              looks))
    (format out "Answer as before: one short sentence, then one fenced code block marked lisp holding the forms for what remains to be done, and nothing after it.  When nothing remains, say what was done and give an empty block.")))

(defun declined-words (response first?)
  "What to tell the visitor when RESPONSE has no answer in it, or nil
when it has one: the model's safeguards declined the request
(stop_reason refusal, HTTP 200, no text at all), or, on the FIRST? round,
it said nothing.  Words, because a blank turn looks like a fault, and
because an empty assistant turn in the history is refused by the API,
which would end every later request on the same document."
  (cond ((equal (gethash "stop_reason" response) "refusal")
         (let* ((details (gethash "stop_details" response))
                (why (and (hash-table-p details) (gethash "explanation" details))))
           (format nil "The model declined this request.~@[  ~a~]" (and (stringp why) (plusp (length why)) why))))
        ((and first? (string= (string-trim '(#\Space #\Newline #\Return #\Tab) (reply-text response)) ""))
         "The model gave no answer, so nothing was done.")))

(defun ask (agent prompt &key state-text image-png session-id history (repairs 1)
                           (runner (lambda (code) (run-forms agent code)))
                           (looks 0) picture-of)
  "PROMPT answered by the model and done: the forms it replies with are
run through RUNNER, a function of the code string answering what
run-forms answers (the default calls run-forms; an application wraps
that in its own lock and bindings; it runs on the calling thread).
STATE-TEXT describes the application's state and IMAGE-PNG shows it;
HISTORY is earlier turns, a list of (prompt . assistant-text) oldest
first.  When a form fails and REPAIRS allows, the failure goes back to
the model once and its corrected forms run too.

An application whose operations can SHOW the model something passes
PICTURE-OF, a function of a form's value answering PNG octets and a
caption when that value is a picture (nil otherwise), and LOOKS, how
many rounds of looking one prompt may take.  After a round whose forms
made pictures, they go back to the model with their captions and it
answers again with the forms that remain: so it can look closer before
it acts, and check what it did.  A picture's value in the results is
its caption.

When the model declines (declined-words), what ran before stands, the
words go in the reply and :declined is true.  So too when a call after
the first fails: what ran stands, the failure joins the reply and is
:stopped.  A failure of the first call, before anything ran, is an
error.

A plist: :reply (the prose of every round), :forms (strings),
:results (plists of :form :ok :value :error), :ok, :declined, :stopped, :usage
(:input :output), :rounds (calls of the model) and :assistant (the
replies' text, for the history)."
  (let* ((messages (append (loop for (q . a) in history
                                 collect (user-message q)
                                 collect (assistant-message a))
                           (list (user-message (format nil "~@[~a~%~%~]~a" state-text prompt) image-png))))
         (response (call agent messages :session-id session-id))
         (text (reply-text response))
         (usage (usage response))
         (all-results '())
         (texts '())
         (proses '())
         (rounds 1)
         (ok nil)
         (declined nil)
         (stopped nil))
    (loop
      (let ((words (declined-words response (= rounds 1))))
        (when words
          (push words texts)
          (push words proses)
          (setf ok nil declined t)
          (return)))
      (multiple-value-bind (code reply)
          ;; a later round's answer with no block at all is prose: done
          (if (and (> rounds 1) (not (search "```" text)))
              (values "" text)
              (parse-forms text))
        (push text texts)
        (unless (string= reply "") (push reply proses))
        (multiple-value-bind (results passed)
            (handler-case (funcall runner code)
              (error (e) (values (list (list :form code :ok nil :error (princ-to-string e))) nil)))
          (multiple-value-bind (results pictures) (pictures-shown results picture-of)
            (setf all-results (append all-results results)
                  ok passed)
            (let* ((failed (find-if-not (lambda (r) (getf r :ok)) results))
                   (repair? (and failed (> repairs 0)))
                   (look? (and pictures (> looks 0))))
              (unless (or repair? look?) (return))
              (when repair? (decf repairs))
              (when look? (decf looks))
              (setf messages
                    (append messages
                            (list (assistant-message text)
                                  (user-message (follow-up-text agent failed (and look? pictures) looks)
                                                (and look? (mapcar #'car pictures))))))
              (handler-case (setf response (call agent messages :session-id session-id))
                (error (e)
                  (let ((words (format nil "~a  What ran before that stands." e)))
                    (push words texts)
                    (push words proses)
                    (setf ok nil stopped (princ-to-string e))
                    (return))))
              (setf text (reply-text response)
                    usage (add-usage usage (usage response)))
              (incf rounds))))))
    (list :reply (format nil "~{~a~^~%~}" (reverse proses))
          :forms (mapcar #'(lambda (r) (getf r :form)) (result-plist agent all-results))
          :results (result-plist agent all-results)
          :ok ok
          :declined declined
          :stopped stopped
          :usage usage
          :rounds rounds
          :assistant (format nil "~{~a~^~%~%~}" (reverse texts)))))
