(in-package :gendl-lisply)

;;;; Lisply Protocol for Claude integration

;; This file contains functions to help define the Lisply Protocol
;; for Claude to interact with Gendl objects

(defvar *lisply-endpoint-prefix* "/lisply")
(defvar *lisply-eval-endpoint* "/lisp-eval")
(defvar *lisply-ping-endpoint* "/ping-lisp")
