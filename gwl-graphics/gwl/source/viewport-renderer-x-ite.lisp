;;
;; Copyright 2026 Genworks International
;;
;; This source file is part of the General-purpose Declarative
;; Language project (Gendl).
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

(defparameter *x-ite-helper-path* "/gwl-x-ite-helper.js"
  "String. Where the X_ITE page helper is served, for a renderer that loads
it on demand on a page that did not put it in its head.")

;;
;; The X_ITE renderer for viewport-html-div: the second X3D browser
;; beside x3dom, and the one with WebXR.  X3D (ISO/IEC 19775) is the
;; standard; x3dom and X_ITE are two independent implementations of
;; it, and the same geom-base x3d lens output feeds both.
;;
;; Two things are different here, both learned the hard way in the
;; Galaxy World cockpit (2026-08-31 .. 2026-09-04):
;;
;; 1. THE DOCUMENT IS Y-UP.  WebXR is y-up by decree, and X_ITE
;;    straightens every bound eye's horizon to +Y while a headset
;;    pose stands, whatever the StraightenHorizon option says -- a
;;    z-up scene's eye loses its roll and the world twists a quarter
;;    turn.  So the geometry (Gendl authors z-up) stands inside a
;;    wrapper Transform turned a quarter about +x, and the eyes are
;;    turned by the same quarter and stand OUTSIDE it (x3d lens
;;    viewpoints :y-up? t).  On the desktop this is invisible: the
;;    view is the same view.
;;
;; 2. THE HEADSET SEAT.  Entering an immersive session, the wrapper
;;    is scaled and translated so the model's bounding sphere spans
;;    xr-model-size meters at xr-table-height, xr-stand-off ahead of
;;    a standing viewer, and a y-up seat viewpoint at xr-eye-height is
;;    bound.  Leaving the session restores the desktop document and
;;    the previously bound eye.  The page-side helper also asks WebXR
;;    for hand-tracking, drives a stand-in gamepad from the pinch,
;;    lifts X_ITE's 80 fps frame cap, and switches to a lean render
;;    profile while a session stands -- the same shims the Galaxy
;;    World cockpit carries, and the same three patches offered to
;;    X_ITE upstream.
;;
;; 3. THE PASSTHROUGH (2026-09-08).  With xr-session-mode :ar the
;;    headset button asks for an immersive-ar session instead: the
;;    helper sets X_ITE's XRSessionMode, asks for a local-floor
;;    reference space in place of X_ITE's 'local' (so the scene's
;;    floor is the room's floor and the seat is the origin itself),
;;    and clears a DEF'd Background while the session stands, so the
;;    room shows through around the model, which rests on the floor
;;    xr-stand-off ahead.  Written against the WebXR AR module and
;;    X_ITE 16.2.0's WebXR component; awaiting its first headset.
;;
;; 4. THE REMEMBERED VIEW (2026-09-09).  The pose the user navigates
;;    to is posted quietly to the server once it settles (the examine
;;    viewer spins on after a release) and bound again on the pane's
;;    next render -- a reload, a tree click -- in place of the
;;    projection's eye and its viewAll, the way the x3dom renderer
;;    remembers its viewpoint.  X_ITE raises no viewpoint-changed
;;    event; the page listens for the gestures on the canvas and reads
;;    the navigated pose through the SAI (the internal node behind
;;    browser.activeViewpoint carries getUserPosition and friends).
;;    The pose is kept in the y-up document frame, as reported, and
;;    written back verbatim; it is stamped with the projection it was
;;    captured under, so View > Top afterwards shows Top.
;;

(define-object viewport-renderer-x-ite (viewport-renderer-mixin)

  :input-slots
  (("Number. Meters. In an immersive (headset) session the model's bounding sphere
is scaled to span this many meters. Defaults to 1.0."
    xr-model-size 1.0)
   ("Number. Meters. Height of the model's center above the floor in an immersive
session. Defaults to 1.0 (a table), or in :ar mode to xr-floor-height, which
stands the model's lowest point on the real floor."
    xr-table-height (if (the ar?) (the xr-floor-height) 1.0))
   ("Number. Meters. Distance of the model's center ahead of the viewer in an
immersive session. Defaults to 1.5."
    xr-stand-off 1.5)
   ("Number. Meters. Eye height of the seat viewpoint bound in an immersive
session. Defaults to 1.6 (a standing viewer)."
    xr-eye-height 1.6)
   ("Boolean. Whether to fit the whole scene into the view (browser.viewAll)
once the document stands. Defaults to t."
    view-all? t)
   ("Keyword, :vr or :ar. The WebXR session the pane's headset button starts:
:vr seats the viewer in the scene with the model on a table ahead; :ar asks for
a passthrough session and stands the model on the floor of the room the viewer
is in. Defaults to the containing viewport's xr-session-mode."
    xr-session-mode (the containing-viewport xr-session-mode)))

  :computed-slots
  ((x-ite-id (string-append (the dom-id) "-x-ite-section"))
   (world-def (string-append (the dom-id) "-world"))
   (nav-def (string-append (the dom-id) "-nav"))
   (seat-def (string-append (the dom-id) "-xr-seat"))
   (bg-def (string-append (the dom-id) "-xr-bg"))
   (ar? (eql (the xr-session-mode) :ar))
   (view-id-prefix (string-append (the dom-id) "-view-"))

   (empty? (and (null (the display-list-objects))
                (null (the display-list-object-roots))))

   ;; THE REMEMBERED VIEW: plists (:x :y :z) and (:x :y :z :angle) as
   ;; the page posts them, y-up document frame; nil until the user
   ;; navigates.  The eye itself is the viewport's (x3d-pose, z-up model
   ;; frame), so a switch to x3dom and back keeps it; these are it turned
   ;; into this document's frame.  user-view-key is the projection it
   ;; was captured under, stamped by the sync function.
   (user-position (let ((p (getf (the containing-viewport x3d-pose) :position)))
                    (when p (let ((v (geom-base::z-up->y-up (make-vector (first p) (second p) (third p)))))
                              (list :x (get-x v) :y (get-y v) :z (get-z v))))))
   (user-orientation (let ((o (getf (the containing-viewport x3d-pose) :orientation)))
                       (when o (destructuring-bind (x y z angle) (geom-base::z-up->y-up-orientation o)
                                 (list :x x :y y :z z :angle angle)))))
   (user-center-of-rotation (let ((c (getf (the containing-viewport x3d-pose) :center-of-rotation)))
                              (when c (let ((v (geom-base::z-up->y-up (make-vector (first c) (second c) (third c)))))
                                        (list :x (get-x v) :y (get-y v) :z (get-z v))))))
   (user-field-of-view (getf (the containing-viewport x3d-pose) :field-of-view))
   (user-view-key (getf (the containing-viewport x3d-pose) :view-key))
   (user-view-def (string-append (the dom-id) "-view-user"))
   (user-view? (and (the user-position) (the user-orientation)
                    (eql (the user-view-key) (the containing-viewport projection-key))
                    t))

   ;; The remembered eye, first in the file so it is the one bound at
   ;; load; the helper skips viewAll when it stands.
   (user-view-x3d
    (if (the user-view?)
        (format nil "<Viewpoint DEF=\"~a\" id=\"~a\" description=\"Remembered view\" position=\"~a\" orientation=\"~a\"~@[ centerOfRotation=\"~a\"~]~@[ fieldOfView=\"~,6f\"~]></Viewpoint>"
                (the user-view-def) (the user-view-def)
                (the (xyz-string (the user-position)))
                (the (xyz-string (the user-orientation) :angle? t))
                (and (the user-center-of-rotation)
                     (the (xyz-string (the user-center-of-rotation))))
                (and (numberp (the user-field-of-view)) (the user-field-of-view)))
        ""))

   ;; The model's bounding sphere, z-up model coordinates; the
   ;; headset fit is computed from it.
   (bounding-sphere (unless (the empty?) (the view-object bounding-sphere)))

   (xr-scale (let ((radius (and (the bounding-sphere)
                                (getf (the bounding-sphere) :radius))))
               (if (and radius (plusp radius))
                   (/ (the xr-model-size) (* 2 radius))
                   1.0)))

   ;; Meters from the floor up to the model's center when its lowest
   ;; point (the z-min of the drawing's 3d-box; z is up in the model)
   ;; rests on the floor at the headset scale.  The bounding sphere's
   ;; radius stands in when the box is not to be had.
   (xr-floor-height
    (let* ((center (if (the bounding-sphere)
                       (getf (the bounding-sphere) :center)
                       (make-point 0 0 0)))
           (radius (or (and (the bounding-sphere) (getf (the bounding-sphere) :radius)) 0))
           (box (ignore-errors (the view-object 3d-box)))
           (z-min (if (and box (first box)) (get-z (first box)) (- (get-z center) radius))))
      (* (the xr-scale) (- (get-z center) z-min))))

   ;; A Transform applies scale, then rotation, then translation: a
   ;; model point p lands at T + R(s p).  We want the model's center to
   ;; land at the table, ahead of the viewer, so T = target - R(s c).
   (xr-translation
    (let* ((center (if (the bounding-sphere)
                       (getf (the bounding-sphere) :center)
                       (make-point 0 0 0)))
           (target (make-point 0 (the xr-table-height) (- (the xr-stand-off))))
           (scaled (geom-base::z-up->y-up (scalar*vector (the xr-scale) center))))
      (subtract-vectors target scaled)))

   ;; In :ar mode the seat is the reference space's own origin: the
   ;; helper asks for a local-floor space, so the scene's floor is the
   ;; room's floor and the headset supplies the eye height itself.
   (xr-seat-position (if (the ar?)
                         (make-point 0 0 0)
                         (make-point 0 (the xr-eye-height) 0)))

   (xr-seat-rotation
    (geom-base::look-at-rotation
     (if (the ar?)
         (make-vector 0 0 -1)
         (subtract-vectors (make-point 0 (the xr-table-height) (- (the xr-stand-off)))
                           (the xr-seat-position)))
     (make-vector 0 1 0)))

   ;; The eyes, y-up, and one NavigationInfo, from the x3d lens.
   (viewpoints-x3d
    (with-output-to-string (ss)
      (with-format (x3d ss)
        (write-the view-object (viewpoints :y-up? t
                                           :id-prefix (the view-id-prefix)
                                           :nav-def (the nav-def))))))

   ;; the headset seat: y-up, at eye height, looking at the table.
   ;; Bound by the helper on session start.  Written with format so
   ;; DEF keeps its case (cl-who downcases all-caps attribute names).
   (seat-x3d
    (format nil "<Viewpoint DEF=\"~a\" id=\"~a\" description=\"Headset seat\" position=\"~a\" orientation=\"~a\"></Viewpoint>"
            (the seat-def) (the seat-def)
            (geom-base::x3d-point-string (the xr-seat-position))
            (geom-base::x3d-rotation-string (the xr-seat-rotation))))

   (scene-contents-x3d
    (with-output-to-string (ss)
      (with-format (x3d ss)
        (write-the view-object scene-contents))))

   ;; :ar only: a Background of the viewport's own color, DEF'd so the
   ;; helper can clear it while a passthrough session stands.  It goes
   ;; first in the file, so it is the one bound; the lens's own
   ;; Background, inside the wrapper, never reaches the top of the
   ;; stack.
   (ar-background-x3d
    (if (the ar?)
        (let ((color (lookup-color (the view-object background-color))))
          (format nil "<Background DEF=\"~a\" skyColor=\"~,4f ~,4f ~,4f\" transparency=\"0\"></Background>"
                  (the bg-def) (get-x color) (get-y color) (get-z color)))
        ""))

   ;; The scene as one standalone X3D XML document.  PROFILE INTERCHANGE
   ;; (2026-10-02), with the three components it lacks for what the
   ;; lenses write: Shape 2 (LineProperties), Navigation 2 (Billboard),
   ;; Text 1 (Text, FontStyle; declared only when the scene holds a
   ;; Text node: X_ITE fetches 257 KB and its fonts for it).  Everything else the x3d lenses of
   ;; geom-base and surf emit is in the profile: Shape, Appearance,
   ;; Material, Transform, Group, Coordinate, IndexedLineSet,
   ;; IndexedFaceSet, Box, Cone, Cylinder, Sphere, PixelTexture,
   ;; MetadataString, Viewpoint, NavigationInfo, Background.  Profile
   ;; Full had X_ITE fetch every component it has -- CAD, DIS, HAnim,
   ;; Geospatial, particles, physics -- about 4 MB the scene never used.
   ;; A lens that learns a node outside these says so here.
   (scene-document
    (string-append
     "<?xml version=\"1.0\" encoding=\"UTF-8\"?><X3D profile=\"Interchange\" version=\"4.0\"><head><component name=\"Shape\" level=\"2\"/><component name=\"Navigation\" level=\"2\"/>"
     (let ((contents (the scene-contents-x3d)))
       (if (or (search "<Text " contents) (search "<Text>" contents))
           "<component name=\"Text\" level=\"1\"/>"
           ""))
     "</head><Scene>"
     (the user-view-x3d)
     (the viewpoints-x3d)
     (the seat-x3d)
     (the ar-background-x3d)
     ;; the y-up wrapper: the whole z-up world, turned
     (format nil "<Transform DEF=\"~a\" rotation=\"~a\">"
             (the world-def) geom-base::*z-up->y-up-rotation-string*)
     (the scene-contents-x3d)
     "</Transform></Scene></X3D>"))

   ;; The canvas stands empty; the document rides on it as an
   ;; (entity-escaped) data attribute, which the HTML parser leaves
   ;; alone -- element and attribute case survive, as does the MFString
   ;; quoting -- and the helper loads it through X_ITE's
   ;; createX3DFromString + replaceWorld.  Two carriers were tried
   ;; first (2026-09-05): inline X3D children of the canvas, which
   ;; X_ITE's DOM integration parses through the HTML-parsed DOM where
   ;; every node name arrives upper-cased (nothing rendered); and a
   ;; script element of type model/x3d+xml, which gdlAjax's section
   ;; update evals along with every other script tag (SyntaxError,
   ;; and the sections after it went unprocessed).
   ;;
   ;; THE CANVAS IS KEPT (2026-10-01, gendl #5).  What is written here
   ;; is a MOUNT, a plain div carrying the document, not the canvas
   ;; itself: an <x3d-canvas> in the html would make a new X_ITE
   ;; browser, and with it a new WebGL context, at every section update
   ;; (gdlAjax replaces the section's innerHTML), and the old contexts
   ;; were never let go -- Chrome keeps sixteen, then drops the oldest
   ;; with "Too many active WebGL contexts".  The renderer's cleanup
   ;; parks the live canvas before gdlAjax replaces the section; the
   ;; helper's mount then puts that same canvas in the mount's place
   ;; and only the scene is swapped (replaceWorld).  A canvas nobody
   ;; claims in the same task (the format changed, the pane emptied)
   ;; has its context released.  The first render makes the canvas.
   (content
    (with-lhtml-string ()
      (if (the empty?)
          (htm
           ((:div :id "empty-viewport" :class "empty-viewport")
            (:p "No graphics objects specified")))
          (htm
           ;; cl-who writes attribute values raw, so the document is
           ;; escaped here by hand (quotes, angle brackets, ampersands)
           ((:div :data-gwl-x-ite-mount (the x-ite-id)
             :data-gwl-scene (cl-who:escape-string-minimal-plus-quotes (the scene-document))
             :style "width:100%;height:100%;display:block;"))))))

   (renderer-specific-ps
    `(let* ((x-ite-id ,(the x-ite-id))
            (settle-tmr nil)
            (renderer-specific-cleanup
              (lambda ()
                (when settle-tmr (ps:chain window (clear-timeout settle-tmr)))
                ;; the canvas is parked, not dropped: the next render
                ;; mounts it again (see content)
                (let ((helper (ps:aref window "GWL_XITE")))
                  (when helper (ps:chain helper (park x-ite-id)))))))

       ((ps:@ GDL register-cleanup) dom-id (lambda ()
                                             (cleanup-viewport renderer-specific-cleanup)))

       (ps:var check-tmr nil)

       ;; THE REMEMBERED VIEW: after a navigation gesture the pose is
       ;; sampled every 250 ms until two samples agree (the examine
       ;; viewer spins on after a release; 4 s cap), then posted
       ;; quietly -- once per distinct pose, never while a headset
       ;; session stands (the helper answers null then).
       (ps:var last-posted nil)

       (ps:var post-pose
               (lambda (pose)
                 (let ((args (ps:create
                              "position"           (ps:@ pose position)
                              "orientation"        (ps:@ pose orientation)
                              "center-of-rotation" (ps:@ pose center-of-rotation)
                              "field-of-view"      (ps:@ pose field-of-view))))
                   ((ps:aref window "GWL_CALL_KV")
                    iid rp rprp ":sync-x-ite-viewpoint-quietly!" args t))))

       (ps:var settle
               (lambda (prev n)
                 (let* ((helper (ps:aref window "GWL_XITE"))
                        (pose (when helper (ps:chain helper (pose x-ite-id))))
                        (key (when pose (ps:chain -j-s-o-n (stringify pose)))))
                   (when pose
                     (if (or (eql key prev) (>= n 16))
                         (unless (eql key last-posted)
                           (setq last-posted key)
                           (post-pose pose))
                         (setq settle-tmr
                               (ps:chain window
                                         (set-timeout (lambda () (settle key (+ n 1)))
                                                      250))))))))

       (ps:var on-navigate
               (lambda ()
                 (when settle-tmr (ps:chain window (clear-timeout settle-tmr)))
                 (setq settle-tmr
                       (ps:chain window (set-timeout (lambda () (settle nil 0)) 250)))))

       ;; the ↺ button: forget the remembered view on the server, NOT
       ;; quietly, so the pane re-renders on the projection's eye with
       ;; viewAll, as it does when nothing is remembered
       (setq reset-callback
             (lambda ()
               (when settle-tmr (ps:chain window (clear-timeout settle-tmr)))
               ((ps:aref window "GWL_CALL_KV")
                iid rp rprp ":reset-x-ite-viewpoint!" (ps:create) ps:false)))

       (ps:var initialize
               (lambda ()
                 (let ((helper (ps:aref window "GWL_XITE")))
                   (if helper
                       (progn
                         (ps:chain helper
                                   (init x-ite-id
                                         (ps:create
                                          "worldDef" ,(the world-def)
                                          "navDef" ,(the nav-def)
                                          "seatDef" ,(the seat-def)
                                          "bgDef" ,(the bg-def)
                                          "xrMode" ,(if (the ar?) "ar" "vr")
                                          "firstView" ,(if (the user-view?)
                                                           (the user-view-def)
                                                           (format nil "~a~(~a~)"
                                                                   (the view-id-prefix)
                                                                   (the containing-viewport projection-key)))
                                          "viewAll" ,(if (and (the view-all?) (not (the user-view?)))
                                                         t 'ps:false)
                                          "xrScale" ,(the xr-scale)
                                          "xrTranslation" (array ,(get-x (the xr-translation))
                                                                 ,(get-y (the xr-translation))
                                                                 ,(get-z (the xr-translation))))))
                         (ps:chain helper (watch x-ite-id on-navigate))
                         (observe-resize resize-callback)
                         (observe-reset reset-callback))
                       (setq check-tmr (ps:chain window (set-timeout initialize 200)))))))

       ;; X_ITE and its helper from the page's head, or loaded now: a
       ;; page that leaves them out (use-x-ite? nil) pays for them only
       ;; when a pane turns to X_ITE, and once
       (ps:var start
               (lambda ()
                 (if (and (ps:aref window "GWL_XITE")
                          (ps:chain window custom-elements (get "x3d-canvas")))
                     (initialize)
                     (ps:chain -promise
                               (all (array ((ps:@ GDL require-script) ,*x-ite-helper-path*)
                                           ((ps:@ GDL require-script) ,(x-ite-script-url (the local-assets?)))))
                               (then (lambda () (initialize)))
                               (catch (lambda (e) (ps:chain console (error e))))))))

       (on-ready start))))

  :functions
  ((sync-x-ite-viewpoint-quietly!
    (&key position orientation center-of-rotation field-of-view)
    "Remember the navigated pose the page posts (y-up document frame),
stamped with the projection now showing; forget it when POSITION or
ORIENTATION is missing."
    (flet ((xyz (plist) (when plist (destructuring-bind (&key x y z &allow-other-keys) plist
                                      (when (and (numberp x) (numberp y) (numberp z))
                                        (let ((v (geom-base::y-up->z-up (make-vector x y z))))
                                          (list (get-x v) (get-y v) (get-z v))))))))
      (let ((position (xyz position))
            (orientation (when orientation
                           (destructuring-bind (&key x y z angle &allow-other-keys) orientation
                             (when (every #'numberp (list x y z angle))
                               (geom-base::y-up->z-up-orientation (list x y z angle)))))))
        (if (and position orientation)
            ;; kept on the viewport, in the model's z-up frame
            (the containing-viewport
                 (set-slot! :x3d-pose
                            (list :position position :orientation orientation
                                  :center-of-rotation (xyz center-of-rotation)
                                  :field-of-view (and (numberp field-of-view) field-of-view)
                                  :view-key (the containing-viewport projection-key))))
            (the reset-x-ite-viewpoint!))))
    "synced.")

   (reset-x-ite-viewpoint!
    ()
    "Forget the remembered view; the next render binds the projection's
eye and fits the scene again."
    (the containing-viewport (set-slot! :x3d-pose nil))
    "reset")

   (xyz-string
    (plist &key angle?)
    "String. A posted (:x :y :z) or (:x :y :z :angle) plist as an X3D
attribute value, or nil when a component is missing."
    (destructuring-bind (&key x y z angle) plist
      (when (and (numberp x) (numberp y) (numberp z))
        (if angle?
            (when (numberp angle) (format nil "~,6f ~,6f ~,6f ~,6f" x y z angle))
            (format nil "~,6f ~,6f ~,6f" x y z)))))))


;;
;; The page-side helper, emitted once into the head of a base-html-page
;; whose use-x-ite? is true, right after the X_ITE script.  Plain
;; JavaScript: it talks to X_ITE's Scene Access Interface (named nodes,
;; fields), and to WebXR.  Everything is best-effort and guarded; a
;; miss leaves the canvas rendering as X_ITE would on its own.
;;
(defparameter *x-ite-helper-js* "
(function () {
  if (window.GWL_XITE) return;
  var X = { viewports: {}, active: false };
  function canvasOf (id) { return document.getElementById(id); }
  function each (fn) { Object.keys(X.viewports).forEach(function (k) { try { fn(X.viewports[k]); } catch (e) {} }); }
  function named (browser, def) { try { return browser.currentScene.getNamedNode(def); } catch (e) { return null; } }
  function setVec3 (node, field, x, y, z) {
    try { node.getField(field).setValue(new X3D.SFVec3f(x, y, z)); } catch (e) {
      try { node[field] = new X3D.SFVec3f(x, y, z); } catch (e2) {} }
  }
  function setMFString (node, field, s) {
    try { node.getField(field).setValue(new X3D.MFString(s)); } catch (e) {
      try { node[field] = new X3D.MFString(s); } catch (e2) {} }
  }
  function setFloat (node, field, x) {
    try { node.getField(field).setValue(x); } catch (e) {
      try { node[field] = x; } catch (e2) {} }
  }
  function bind (node) {
    // set_bind TRUE on a node already marked bound is a no-op by
    // spec; toggling FALSE first clears a stale entry
    try { var f = node.getField('set_bind'); f.setValue(false); f.setValue(true); } catch (e) {
      try { node.set_bind = false; node.set_bind = true; } catch (e2) {} }
  }
  function option (browser, name, value) { try { browser.setBrowserOption(name, value); } catch (e) {} }
  // THE LEAN PROFILE and THE FRAME CAP: X_ITE skips any frame within
  // 1/MaximumFrameRate (default 80) of the last, so a 90 Hz headset
  // sees every other frame dropped; and it draws each eye into a
  // multisampled framebuffer at HIGH quality, double work on a
  // mobile GPU.  Uncapped and lean while a session stands.
  function xrProfile (browser, on) {
    option(browser, 'MaximumFrameRate', on ? 1000 : 80);
    option(browser, 'Multisampling', on ? 0 : 4);
    option(browser, 'PrimitiveQuality', on ? 'MEDIUM' : 'HIGH');
    option(browser, 'TextureQuality', on ? 'MEDIUM' : 'HIGH');
  }
  // THE HANDS: X_ITE asks WebXR for a bare session and presses by
  // gamepad button 0, which a hand does not carry.  Any input source
  // arriving without a gamepad gets a stand-in one driven by the
  // session's own selectstart/selectend (the pinch), so X_ITE's ray,
  // hit and press logic run unchanged.
  function armHands (session) {
    var fake = new Map();
    function fakeFor (src) {
      if (src.gamepad) return null;
      var g = { buttons: [{ pressed: false, touched: false, value: 0 }], axes: [], hapticActuators: [] };
      try { Object.defineProperty(src, 'gamepad', { value: g, configurable: true }); } catch (e) { return null; }
      return g;
    }
    session.addEventListener('inputsourceschange', function (ev) {
      Array.prototype.forEach.call(ev.added || [], function (src) { var g = fakeFor(src); if (g) fake.set(src, g); });
      Array.prototype.forEach.call(ev.removed || [], function (src) { fake.delete(src); });
    });
    function press (on) {
      return function (ev) {
        var g = fake.get(ev.inputSource);
        if (g) { g.buttons[0].pressed = on; g.buttons[0].touched = on; g.buttons[0].value = on ? 1 : 0; }
      };
    }
    session.addEventListener('selectstart', press(true));
    session.addEventListener('selectend', press(false));
  }
  if (navigator.xr && !navigator.xr.gwlWrapped) {
    var origRequest = navigator.xr.requestSession.bind(navigator.xr);
    navigator.xr.gwlWrapped = true;
    navigator.xr.requestSession = function (mode, opts) {
      var o = Object.assign({}, opts || {});
      var feats = (o.optionalFeatures || []).slice();
      if (feats.indexOf('hand-tracking') < 0) feats.push('hand-tracking');
      // THE FLOOR: a passthrough session wants the room's floor as its
      // origin, and X_ITE asks only for a 'local' space
      var ar = (mode === 'immersive-ar');
      if (ar && feats.indexOf('local-floor') < 0) feats.push('local-floor');
      o.optionalFeatures = feats;
      return origRequest(mode, o).then(function (session) {
        try { armHands(session); } catch (e) {}
        if (ar) {
          try {
            var origRef = session.requestReferenceSpace.bind(session);
            session.requestReferenceSpace = function (type) {
              if (type !== 'local') return origRef(type);
              return origRef('local-floor').catch(function () { return origRef('local'); });
            };
          } catch (e) {}
        }
        X.active = true;
        each(function (v) { v.enterXR(); });
        session.addEventListener('end', function () { X.active = false; each(function (v) { v.exitXR(); }); });
        return session;
      });
    };
  }
  // THE KEPT CANVAS (gendl #5).  A section update parks the live
  // canvas (park, from the renderer's cleanup) and the new render's
  // mount div gets it back (mount, from init), so one X_ITE browser
  // and one WebGL context serve every render of a pane.  A canvas
  // left parked when the task ends -- the pane went to another format,
  // or emptied -- has its context released at once rather than left
  // for the collector; Chrome holds only sixteen.
  X.parked = {};
  function glOf (cv) {
    var gl = null;
    try { gl = cv.browser && typeof cv.browser.getContext === 'function' ? cv.browser.getContext() : null; } catch (e) {}
    if (!gl) {
      try {
        var c = cv.shadowRoot && cv.shadowRoot.querySelector('canvas');
        gl = c && (c.getContext('webgl2') || c.getContext('webgl'));
      } catch (e) {}
    }
    return gl;
  }
  function release (cv) {
    try { var ext = glOf(cv) && glOf(cv).getExtension('WEBGL_lose_context'); if (ext) ext.loseContext(); } catch (e) {}
  }
  X.release = release;
  X.park = function (id) {
    delete X.viewports[id];
    var cv = canvasOf(id);
    if (!cv || cv.tagName.toLowerCase() !== 'x3d-canvas') return;
    if (X.parked[id] && X.parked[id] !== cv) release(X.parked[id]);
    X.parked[id] = cv;
    cv.remove();
    setTimeout(function () {
      if (X.parked[id] === cv) { delete X.parked[id]; release(cv); }
    }, 0);
  };
  X.mount = function (id) {
    var mount = document.querySelector('[data-gwl-x-ite-mount=\"' + id + '\"]');
    if (!mount) return canvasOf(id);   // the canvas was written into the html
    var cv = X.parked[id];
    delete X.parked[id];
    if (!cv) {
      cv = document.createElement('x3d-canvas');
      cv.id = id;
      cv.setAttribute('splashScreen', 'false');
    }
    cv.setAttribute('style', mount.getAttribute('style') || 'width:100%;height:100%;display:block;');
    cv.setAttribute('data-gwl-scene', mount.getAttribute('data-gwl-scene') || '');
    mount.replaceWith(cv);
    return cv;
  };
  X.init = function (id, opts) {
    X.mount(id);
    var v = X.viewports[id] || (X.viewports[id] = { id: id, opts: opts, browser: null, prev: null, tries: 0 });
    v.opts = opts;
    v.enterXR = function () {
      var b = v.browser; if (!b) return;
      var world = named(b, opts.worldDef), seat = named(b, opts.seatDef), nav = named(b, opts.navDef);
      try { v.prev = b.activeViewpoint; } catch (e) { v.prev = null; }
      xrProfile(b, true);
      if (world) { var s = opts.xrScale, t = opts.xrTranslation; setVec3(world, 'scale', s, s, s); setVec3(world, 'translation', t[0], t[1], t[2]); }
      // no examine viewer under a pose: a thumbstick would tumble
      // the model, and any stick drift counts as a live drag
      if (nav) setMFString(nav, 'type', 'NONE');
      if (seat) bind(seat);
      // THE PASSTHROUGH: the sky goes clear, and the room shows through
      if (opts.xrMode === 'ar') { var bg = named(b, opts.bgDef); if (bg) setFloat(bg, 'transparency', 1); }
    };
    v.exitXR = function () {
      var b = v.browser; if (!b) return;
      var world = named(b, opts.worldDef), nav = named(b, opts.navDef);
      xrProfile(b, false);
      if (world) { setVec3(world, 'scale', 1, 1, 1); setVec3(world, 'translation', 0, 0, 0); }
      if (nav) setMFString(nav, 'type', ['EXAMINE', 'ANY']);
      if (opts.xrMode === 'ar') { var bg = named(b, opts.bgDef); if (bg) setFloat(bg, 'transparency', 0); }
      var back = v.prev || named(b, opts.firstView);
      if (back) bind(back);
      if (opts.viewAll) { try { b.viewAll(0); } catch (e) {} }
    };
    v.fit = function () {
      var b = v.browser; if (!b || X.active) return;
      try { b.viewAll(0); } catch (e) {}
    };
    function wired (b) {
      v.browser = b;
      // the twist on the desktop: the examine viewer straightens the
      // horizon to +Y, and top/bottom eyes carry another up
      option(b, 'StraightenHorizon', false);
      option(b, 'Notifications', false);
      // which session the headset button asks for (X_ITE re-checks
      // support and shows or hides the button accordingly)
      option(b, 'XRSessionMode', opts.xrMode === 'ar' ? 'IMMERSIVE_AR' : 'IMMERSIVE_VR');
      if (X.active) v.enterXR();
      else if (opts.viewAll) { try { b.viewAll(0); } catch (e) {} }
    }
    (function start () {
      var cv = canvasOf(id);
      if (!cv) return;               // the section is gone; nothing to wire
      var b = cv.browser;
      var doc = cv.getAttribute('data-gwl-scene');
      if (!b || !doc || typeof window.X3D === 'undefined') { if (v.tries++ < 150) setTimeout(start, 200); return; }
      if (v.loading) return;
      v.loading = true;
      // a kept canvas may still be loading an earlier render's
      // document: only the latest one asked for is put in the world
      var turn = cv.gwlLoadTurn = (cv.gwlLoadTurn || 0) + 1;
      // the document rides on the canvas as an attribute; X_ITE
      // parses it as XML, not through the HTML DOM
      b.createX3DFromString(doc)
        .then(function (scene) { if (cv.gwlLoadTurn === turn) return b.replaceWorld(scene); })
        .then(function () { v.loading = false; if (cv.gwlLoadTurn === turn) wired(b); })
        .catch(function (e) { v.loading = false; try { console.error('GWL_XITE ' + id + ': ' + (e && e.message ? e.message : e)); } catch (e2) {} });
    })();
    return v;
  };
  X.dispose = function (id) { delete X.viewports[id]; };
  X.fit = function (id) { var v = X.viewports[id]; if (v) v.fit(); };
  // THE REMEMBERED VIEW: the navigated pose, read through the SAI.
  // browser.activeViewpoint is the external node; its getValue() is
  // the internal one, which carries the user offsets (X_ITE 16).
  function internal (node) {
    try { if (node && typeof node.getValue === 'function') { var n = node.getValue(); if (n && typeof n.getUserPosition === 'function') return n; } } catch (e) {}
    return (node && typeof node.getUserPosition === 'function') ? node : null;
  }
  function xyz (v) { return (v && typeof v.x === 'number') ? { x: v.x, y: v.y, z: v.z } : null; }
  X.pose = function (id) {
    var v = X.viewports[id]; var b = v && v.browser;
    if (!b || X.active) return null;
    var ext = null; try { ext = b.activeViewpoint; } catch (e) { return null; }
    var n = internal(ext); if (!n) return null;
    try {
      var p = xyz(n.getUserPosition()), o = n.getUserOrientation(), c = xyz(n.getUserCenterOfRotation());
      if (!p || !o) return null;
      var fov = null;
      try { fov = (typeof n.getUserFieldOfView === 'function') ? n.getUserFieldOfView() : ext.fieldOfView; } catch (e) {}
      if (typeof fov !== 'number' || !isFinite(fov)) fov = null;
      return { position: p, orientation: { x: o.x, y: o.y, z: o.z, angle: o.angle }, centerOfRotation: c, fieldOfView: fov };
    } catch (e) { return null; }
  };
  // fn runs after each navigation gesture on the canvas (the events
  // are composed, so they cross X_ITE's shadow root)
  X.watch = function (id, fn) {
    var cv = canvasOf(id); if (!cv) return;
    var types = ['pointerup', 'wheel', 'keyup', 'touchend'];
    if (cv.gwlNavHandler) types.forEach(function (t) { cv.removeEventListener(t, cv.gwlNavHandler); });
    cv.gwlNavHandler = function () { try { fn(); } catch (e) {} };
    types.forEach(function (t) { cv.addEventListener(t, cv.gwlNavHandler, { passive: true }); });
  };
  window.GWL_XITE = X;
})();
")

(defun publish-x-ite-helper (server)
  (publish :path *x-ite-helper-path* :server server
           :content-type "application/javascript"
           :function #'(lambda (req ent)
                         (with-http-response (req ent)
                           (with-http-body (req ent)
                             (write-string *x-ite-helper-js* (request-reply-stream req)))))))

(pushnew 'publish-x-ite-helper *publishers*)

(defun gwl-x-ite-helper/script ()
  "The page-side X_ITE helper (window.GWL_XITE): viewport registration, the
headset seat, the WebXR shims.  Emitted by base-html-page when use-x-ite? is true."
  *x-ite-helper-js*)
