;;
;; Copyright 2026 Genworks International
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

(in-package :gwl)

;;; Reader controls: the light/dark switch, the text-size pill and
;;; the "remembered switches" mechanism, as Parenscript-generated
;;; scripts for any base-html-page.  Elevated 2026-09-21 from the
;;; krishna-iast properties (where each was a hand-written JavaScript
;;; string with Lisp values entering through format ~s) so that the
;;; davecooper.name site could carry the same controls without a
;;; second copy.
;;;
;;; The contract is a few attributes on <html> and a class prefix:
;;;
;;;   <html data-theme="light|dark">   an explicit choice; absent, the
;;;                                    page follows prefers-color-scheme
;;;   <html data-size="1".."N">        a text-size step; absent, the default
;;;   <html data-PREFIX-KEY="value">   one remembered switch
;;;
;;; The scripts run from the head: the remembered choices are stamped
;;; on <html> before first paint (no flash of the other theme), and
;;; the controls are added once the body exists.  The stylesheet does
;;; the rest -- `reader-controls-css' supplies a default for the
;;; controls themselves, keyed on CSS custom properties the page may
;;; set, and the page's own rules answer to the attributes.

(defparameter *reader-controls-moon-svg*
  "<svg class='~a-icon-moon' viewBox='0 0 24 24' aria-hidden='true' fill='none' stroke='currentColor' stroke-width='2' stroke-linecap='round' stroke-linejoin='round'><path d='M21 12.8A9 9 0 1 1 11.2 3a7 7 0 0 0 9.8 9.8z'/></svg>"
  "The moon, a format string taking the class prefix.")

(defparameter *reader-controls-sun-svg*
  "<svg class='~a-icon-sun' viewBox='0 0 24 24' aria-hidden='true' fill='none' stroke='currentColor' stroke-width='2' stroke-linecap='round' stroke-linejoin='round'><circle cx='12' cy='12' r='4'/><path d='M12 2v2M12 20v2M4.9 4.9l1.4 1.4M17.7 17.7l1.4 1.4M2 12h2M20 12h2M4.9 19.1l1.4-1.4M17.7 6.3l1.4-1.4'/></svg>"
  "The sun, a format string taking the class prefix.")

(defparameter *reader-controls-default-labels*
  (list :dark "Switch to dark mode" :light "Switch to light mode"
        :larger "Larger text" :smaller "Smaller text")
  "The accessible names of the controls, in English; a page passes
its own locale's.")

(defun reader-controls-script (&key (prefix "gwl") (theme? t) (size? t) (size-steps 3)
                                    (labels *reader-controls-default-labels*)
                                    (theme-key "theme") (size-key "size"))
  "JavaScript, from Parenscript: before first paint, stamp a
remembered theme (localStorage THEME-KEY, \"light\" or \"dark\") and
text-size step (SIZE-KEY, 1..SIZE-STEPS) onto <html data-theme> and
<html data-size>; once the body exists, add the round theme switch
(class PREFIX-theme-toggle, with the moon and sun inline) and the
A-/A+ pill (PREFIX-size-toggle, buttons PREFIX-size-down and
PREFIX-size-up).  Pressing the switch flips the effective theme;
choosing what the OS already says clears the override, so the page
follows the OS again and there is no third \"auto\" state.  LABELS
name the controls (:dark :light :larger :smaller).  THEME? and SIZE?
leave a control out."
  (let ((dark (getf labels :dark)) (light (getf labels :light))
        (larger (getf labels :larger)) (smaller (getf labels :smaller))
        (icons (concatenate 'string
                            (format nil *reader-controls-moon-svg* prefix)
                            (format nil *reader-controls-sun-svg* prefix))))
    (ps:ps*
     `((lambda ()
         (let ((r (ps:@ document document-element))
               (mq (if (ps:@ window match-media)
                       (ps:chain window (match-media "(prefers-color-scheme: dark)"))
                       nil))
               (theme-key ,theme-key)
               (size-key ,size-key)
               (steps ,size-steps))
           ;; the remembered choices, before anything paints
           (ps:try (let ((tt (ps:chain local-storage (get-item theme-key))))
                     (when (or (string= tt "dark") (string= tt "light"))
                       (ps:chain r (set-attribute "data-theme" tt))))
                   (:catch (e) nil))
           (ps:try (let ((z (parse-int (or (ps:chain local-storage (get-item size-key)) "0") 10)))
                     (when (and (> z 0) (<= z steps))
                       (ps:chain r (set-attribute "data-size" (ps:chain z (to-string))))))
                   (:catch (e) nil))
           (defun sys () (if (and mq (ps:@ mq matches)) "dark" "light"))
           (defun eff () (or (ps:chain r (get-attribute "data-theme")) (sys)))
           (defun current-step ()
             (or (parse-int (or (ps:chain r (get-attribute "data-size")) "0") 10) 0))
           (defun set-step (n)
             (setf n (ps:chain -math (max 0 (ps:chain -math (min steps n)))))
             (if n
                 (progn (ps:chain r (set-attribute "data-size" (ps:chain n (to-string))))
                        (ps:try (ps:chain local-storage (set-item size-key (ps:chain n (to-string))))
                                (:catch (e) nil)))
                 (progn (ps:chain r (remove-attribute "data-size"))
                        (ps:try (ps:chain local-storage (remove-item size-key))
                                (:catch (e) nil)))))
           (defun build-size ()
             (let ((p (ps:chain document (create-element "div")))
                   (d (ps:chain document (create-element "button")))
                   (u (ps:chain document (create-element "button"))))
               (setf (ps:@ p class-name) ,(format nil "~a-size-toggle" prefix))
               (setf (ps:@ d type) "button"
                     (ps:@ d class-name) ,(format nil "~a-size-down" prefix)
                     (ps:@ d text-content) "A"
                     (ps:@ d title) ,smaller)
               (ps:chain d (set-attribute "aria-label" ,smaller))
               (setf (ps:@ u type) "button"
                     (ps:@ u class-name) ,(format nil "~a-size-up" prefix)
                     (ps:@ u text-content) "A"
                     (ps:@ u title) ,larger)
               (ps:chain u (set-attribute "aria-label" ,larger))
               (defun paint ()
                 (let ((n (current-step)))
                   (setf (ps:@ d disabled) (<= n 0)
                         (ps:@ u disabled) (>= n steps))))
               (ps:chain d (add-event-listener "click" (lambda () (set-step (- (current-step) 1)) (paint))))
               (ps:chain u (add-event-listener "click" (lambda () (set-step (+ (current-step) 1)) (paint))))
               (ps:chain p (append-child d))
               (ps:chain p (append-child u))
               (paint)
               (ps:chain document body (append-child p))))
           (defun build-theme ()
             (let ((b (ps:chain document (create-element "button"))))
               (setf (ps:@ b type) "button"
                     (ps:@ b class-name) ,(format nil "~a-theme-toggle" prefix)
                     (ps:@ b inner-h-t-m-l) ,icons)
               (defun label ()
                 (let ((l (if (string= (eff) "dark") ,light ,dark)))
                   (ps:chain b (set-attribute "aria-label" l))
                   (setf (ps:@ b title) l)))
               (ps:chain b (add-event-listener
                            "click"
                            (lambda ()
                              (let ((next (if (string= (eff) "dark") "light" "dark")))
                                (if (string= next (sys))
                                    (progn (ps:chain r (remove-attribute "data-theme"))
                                           (ps:try (ps:chain local-storage (remove-item theme-key))
                                                   (:catch (e) nil)))
                                    (progn (ps:chain r (set-attribute "data-theme" next))
                                           (ps:try (ps:chain local-storage (set-item theme-key next))
                                                   (:catch (e) nil))))
                                (label)))))
               (when (and mq (ps:@ mq add-event-listener))
                 (ps:chain mq (add-event-listener "change" label)))
               (label)
               (ps:chain document body (append-child b))))
           (defun build ()
             ,@(when size? '((build-size)))
             ,@(when theme? '((build-theme))))
           (if (string= (ps:@ document ready-state) "loading")
               (ps:chain document (add-event-listener "DOMContentLoaded" build))
               (build))))))))

(defun reader-controls-css (&key (prefix "gwl") (size-scales '("112.5%" "125%" "140%"))
                                 (top "10px") (right "10px"))
  "The default stylesheet for the controls `reader-controls-script'
adds, and the html[data-size] scaling: one rule per step of
SIZE-SCALES, then the switch and the pill fixed at the TOP-RIGHT
corner, sized in px so the chrome does not grow with the text it
scales, and the moon/sun swap for the dark theme (under the media
query for the OS's dark, under the attribute for an explicit
choice).  Colours come from custom properties the page may set --
--PREFIX-controls-ink, --PREFIX-controls-rule,
--PREFIX-controls-surface -- with quiet fallbacks."
  (with-output-to-string (out)
    (loop for scale in size-scales
          for n from 1
          do (format out "html[data-size=\"~d\"]{font-size:~a}~%" n scale))
    (format out ".~a-theme-toggle,.~a-size-toggle{position:fixed;top:~a;z-index:40;height:38px;border-radius:9999px;border:1px solid var(--~a-controls-rule,rgba(128,128,128,.45));background:var(--~a-controls-surface,rgba(255,255,255,.85));color:var(--~a-controls-ink,currentColor);box-shadow:0 1px 2px rgba(0,0,0,.10);-webkit-backdrop-filter:blur(6px);backdrop-filter:blur(6px)}~%"
            prefix prefix top prefix prefix prefix)
    (format out ".~a-theme-toggle{right:~a;width:38px;padding:0;cursor:pointer;display:inline-flex;align-items:center;justify-content:center}~%" prefix right)
    (format out ".~a-theme-toggle svg{width:1.2rem;height:1.2rem;display:block}~%" prefix)
    (format out ".~a-theme-toggle .~a-icon-sun{display:none}~%" prefix prefix)
    (format out ".~a-size-toggle{right:calc(~a + 46px);display:inline-flex;align-items:stretch;overflow:hidden}~%" prefix right)
    (format out ".~a-size-toggle button{width:37px;padding:0;border:0;background:transparent;color:inherit;font-family:inherit;font-weight:700;line-height:1;cursor:pointer}~%" prefix)
    (format out ".~a-size-toggle button:disabled{opacity:.35;cursor:default}~%" prefix)
    (format out ".~a-size-toggle .~a-size-down{font-size:15px}~%" prefix prefix)
    (format out ".~a-size-toggle .~a-size-up{font-size:23px;border-left:1px solid var(--~a-controls-rule,rgba(128,128,128,.45))}~%" prefix prefix prefix)
    (format out "@media (prefers-color-scheme: dark){html:not([data-theme=\"light\"]) .~a-theme-toggle .~a-icon-moon{display:none}html:not([data-theme=\"light\"]) .~a-theme-toggle .~a-icon-sun{display:block}}~%"
            prefix prefix prefix prefix)
    (format out "html[data-theme=\"dark\"] .~a-theme-toggle .~a-icon-moon{display:none}html[data-theme=\"dark\"] .~a-theme-toggle .~a-icon-sun{display:block}~%"
            prefix prefix prefix prefix)))

(defun remembered-switches-script (&key (prefix "sw") defaults toggles)
  "JavaScript, from Parenscript, for a page whose reader chooses among
views with buttons and has the choice remembered.  DEFAULTS is an
alist of (key . default-value), strings; TOGGLES names the keys that
flip between \"on\" and \"off\" from one button.  Before first paint
each key's value -- from the URL (?key=value, which then sticks),
else localStorage (PREFIX-key), else the default -- is stamped on
<html data-PREFIX-key>, so the stylesheet chooses the view with no
flash.  Buttons carry data-PREFIX-set=\"key:value\" and their
aria-pressed follows the state.  The default is forgotten rather
than stored."
  (let ((attr-prefix (format nil "data-~a-" prefix))
        (set-attr (format nil "data-~a-set" prefix))
        (selector (format nil "[data-~a-set]" prefix))
        (storage-prefix (format nil "~a-" prefix)))
    (ps:ps*
     `((lambda ()
         (let ((r (ps:@ document document-element))
               (defaults (ps:create ,@(loop for (k . v) in defaults append (list k v))))
               (toggles (array ,@toggles))
               (state (ps:create))
               (query (ps:create)))
           (defun stored (k)
             (ps:try (ps:chain local-storage (get-item (+ ,storage-prefix k)))
                     (:catch (e) nil)))
           (defun store (k v)
             (ps:try (if (string= v (ps:getprop defaults k))
                         (ps:chain local-storage (remove-item (+ ,storage-prefix k)))
                         (ps:chain local-storage (set-item (+ ,storage-prefix k) v)))
                     (:catch (e) nil)))
           (ps:try (ps:chain location search
                             (replace (ps:regex "/[?&]([a-z]+)=([a-z]+)/g")
                                      (lambda (m k v) (setf (ps:getprop query k) v))))
                   (:catch (e) nil))
           (ps:for-in (k defaults)
             (let ((v (or (ps:getprop query k) (stored k))))
               (setf (ps:getprop state k) (or v (ps:getprop defaults k)))
               (when (ps:getprop query k) (store k v))
               (ps:chain r (set-attribute (+ ,attr-prefix k) (ps:getprop state k)))))
           (defun paint ()
             (let ((bs (ps:chain document (query-selector-all ,selector))))
               (dotimes (i (ps:@ bs length))
                 (let* ((b (aref bs i))
                        (kv (ps:chain b (get-attribute ,set-attr) (split ":"))))
                   (ps:chain b (set-attribute "aria-pressed"
                                              (if (string= (ps:getprop state (aref kv 0)) (aref kv 1))
                                                  "true" "false")))))))
           (defun wire ()
             (let ((bs (ps:chain document (query-selector-all ,selector))))
               (dotimes (i (ps:@ bs length))
                 (ps:chain (aref bs i)
                           (add-event-listener
                            "click"
                            (lambda ()
                              (let* ((kv (ps:chain this (get-attribute ,set-attr) (split ":")))
                                     (k (aref kv 0))
                                     (v (aref kv 1)))
                                (when (>= (ps:chain toggles (index-of k)) 0)
                                  (setf v (if (string= (ps:getprop state k) "on") "off" "on")))
                                (setf (ps:getprop state k) v)
                                (ps:chain r (set-attribute (+ ,attr-prefix k) v))
                                (store k v)
                                (paint))))))
               (paint)))
           (if (string= (ps:@ document ready-state) "loading")
               (ps:chain document (add-event-listener "DOMContentLoaded" wire))
               (wire))))))))


(define-object reader-controls-mixin ()

  :documentation
  (:description "Mix into a base-html-page to give it the light/dark
switch and the text-size pill: `reader-controls-head' is the <style>
and <script> to string-append into `additional-header-content',
ahead of the page's own stylesheet so a remembered choice is on
<html> before anything paints.  The page's stylesheet answers to
<html data-theme> and <html data-size>; the controls' own look comes
from `reader-controls-css' and the three --PREFIX-controls-*
custom properties.")

  :input-slots
  (("String. The class prefix of the controls (PREFIX-theme-toggle,
PREFIX-size-toggle ...) and of the custom properties their default
stylesheet reads.  Defaults to \"gwl\"."
    reader-controls-prefix "gwl")
   ("Boolean. Add the light/dark switch.  Defaults to t."
    theme-switch? t)
   ("Boolean. Add the A-/A+ pill.  Defaults to t."
    text-size-pill? t)
   ("List of strings. The root font-size at each step of the pill, in
CSS units; the length is the number of steps."
    text-size-scales '("112.5%" "125%" "140%"))
   ("Plist. The accessible names of the controls, :dark :light
:larger :smaller, in the page's language."
    reader-controls-labels *reader-controls-default-labels*))

  :computed-slots
  ((reader-controls-script
    (reader-controls-script :prefix (the reader-controls-prefix)
                            :theme? (the theme-switch?)
                            :size? (the text-size-pill?)
                            :size-steps (length (the text-size-scales))
                            :labels (the reader-controls-labels)))

   (reader-controls-style
    (reader-controls-css :prefix (the reader-controls-prefix)
                         :size-scales (the text-size-scales)))

   (reader-controls-head
    (with-cl-who-string ()
      (:style (str (the reader-controls-style)))
      (:script (str (the reader-controls-script)))))))
