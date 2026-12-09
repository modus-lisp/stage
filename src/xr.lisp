;;;; xr.lisp -- virtual reality: a headset's two eyes drawn from a rig in the scene, its controllers as hands and as a
;;;; gamepad.
;;;;
;;;;   (start-kiln-xr)                 stage/kiln: a headset through OpenXR (SteamVR, Meta's runtime, Virtual Desktop,
;;;;                                   a Quest's own) when there is one -- *XR* its device; NIL and the window when not
;;;;   (add-component player 'xr-rig)  where the play area's floor is: its "Head" (the eyes' camera) and its "Left Hand"
;;;;                                   and "Right Hand" follow the headset and the controllers
;;;;   (run-scene scene)               each frame the headset's: both eyes drawn from the head, the window not drawn
;;;;
;;;; The rig's game object is the play area: its origin on the floor at the area's centre, +Y up, -Z ahead; move it (a
;;;; character, a car) and the player moves with it, walking about inside it as they do in the room.  The head and
;;;; hands are its children, posed each frame before any UPDATE.
;;;;
;;;; THE CONTROLLERS, for scripts: (xr-trigger :right) 0..1, (xr-squeeze :left), (xr-stick :left) a vec2, (xr-button-
;;;; down :right :primary) -- :PRIMARY (A, X), :SECONDARY (B, Y), :STICK (pressed), :MENU, :TRIGGER and :GRIP (past
;;;; half) -- (xr-aim-ray :right) the ray it points along, in the world, (xr-haptic :right 0.6 0.1) a buzz.  And as
;;;; gamepad 0, so a game written for a pad plays: the sticks, triggers, A B (right) X Y (left), the grips as the
;;;; shoulders, the sticks pressed, menu.  Taking hold of things, pointing, walking and teleporting: xr-interact.lisp.
;;;;
;;;; BARE HANDS (a Quest's hand tracking, an Index's fingers): with no controller in a hand and its joints tracked,
;;;; the hand stands in for one -- the grip at the palm, a pinch (thumb to forefinger) the trigger, a fist the grip,
;;;; the aim a ray from the shoulder through the pinch -- so what is written for controllers works with hands.
;;;; (xr-hand-tracking-p :right), (xr-hand-joint-position :right :index-tip), (xr-pinch :right) 0..1, (xr-fist :left);
;;;; the joints are OpenXR's 26 (*XR-HAND-JOINTS*).  The rig draws dots at the hand's joints in place of the box.
;;;;
;;;; A DEVICE is what a headset gives: XR-DEVICE-FRAME waits for its next frame and says :DRAW, :SKIP (it shows nothing
;;;; of ours now), :IDLE (no session yet, or paused: draw the window) or :EXIT; then the eyes (XR-DEVICE-EYE: 13 floats,
;;;; position, orientation x y z w, the field of view's angles left right up down, width, height) and the hands
;;;; (XR-DEVICE-HAND: 20 floats, the grip's pose, the aim's, trigger, squeeze, stick x y, button bits, tracked bits) in
;;;; the play area's space, a backend for each eye to draw into, XR-DEVICE-FRAME-END.  kiln/kiln.lisp has kiln-xr's;
;;;; SIMULATED-XR-DEVICE is a headset with no hardware, drawing each eye with the rasterizer, for tests.

(in-package #:stage)

(defexport *xr* xr-device xr-device-frame xr-device-eye-count xr-device-eye xr-device-hand xr-device-eye-backend
  xr-device-frame-end xr-device-haptic xr-device-stop xr-device-name stop-xr
  xr-active-p xr-status xr-focused-p xr-session-state xr-recenters *xr-pause-unfocused* *xr-recenter-hooks*
  xr-device-session sim-xr-focused sim-xr-recenter xr-rig xr-rig-head xr-rig-left-hand xr-rig-right-hand xr-rig-flat-camera xr-rig-controllers
  xr-head xr-hand-object xr-eye-count xr-eye-pose xr-eye-fov
  xr-trigger xr-squeeze xr-stick xr-button-held xr-button-down xr-button-up xr-tracked-p
  xr-hand-position xr-hand-rotation xr-aim-ray xr-haptic *xr-gamepad*
  simulated-xr-device make-simulated-xr-device sim-xr-head-position sim-xr-head-rotation sim-xr-hand sim-xr-set-hand
  sim-xr-backend sim-xr-haptics sim-xr-frames sim-xr-status sim-xr-script
  xr-device-hand-joints *xr-hand-joints* xr-hand-tracking-p xr-hand-joint-position xr-hand-joint-rotation
  xr-hand-joint-radius xr-pinch xr-fist xr-rig-hand-joints)

;;; ---- the device --------------------------------------------------------------------------------------------------

(defvar *xr* nil "The headset RUN-SCENE draws for (an XR-DEVICE), or NIL: the window.")
(defvar *xr-gamepad* 0 "The gamepad index the controllers are fed in as, or NIL for none.")

(defclass xr-device () ())

(defgeneric xr-device-frame (device) (:documentation "Wait for the next frame: :DRAW, :SKIP, :IDLE or :EXIT."))
(defgeneric xr-device-eye-count (device) (:method ((d xr-device)) 2))
(defgeneric xr-device-eye (device i into) (:documentation "Eye I into INTO (13 single-floats): INTO, or NIL."))
(defgeneric xr-device-hand (device i into) (:documentation "Hand I (0 left) into INTO (20 single-floats): INTO, or NIL.")
  (:method ((d xr-device) i into) (declare (ignore i into)) nil))
(defgeneric xr-device-eye-backend (device i) (:documentation "The backend eye I is drawn into this frame, or NIL."))
(defgeneric xr-device-frame-end (device) (:method ((d xr-device)) nil))
(defgeneric xr-device-hand-joints (device i into)
  (:documentation "Hand I's joints, when it is tracked as a hand: into INTO (208 single-floats: 26 joints in
   *XR-HAND-JOINTS*' order, each position x y z, orientation x y z w, radius), INTO; NIL when not.")
  (:method ((d xr-device) i into) (declare (ignore i into)) nil))
(defgeneric xr-device-haptic (device i amplitude seconds) (:method ((d xr-device) i a s) (declare (ignore i a s)) nil))
(defgeneric xr-device-session (device)
  (:documentation "The session: (values STATE RECENTERS) -- STATE :FOCUSED (the app has the controllers), :VISIBLE
   (shown, but the system's menu or the Guardian has them) ...; RECENTERS how many times the space has moved under the
   app (the user recentred).")
  (:method ((d xr-device)) (values :focused 0)))
(defgeneric xr-device-stop (device) (:method ((d xr-device)) nil))
(defgeneric xr-device-name (device) (:method ((d xr-device)) (string-downcase (class-name (class-of d)))))

(defun %xr-floats (n) (make-array n :element-type 'single-float :initial-element 0.0))

(defstruct (xr-state (:conc-name %xs-))
  (status :idle)
  (eyes (vector (%xr-floats 13) (%xr-floats 13)))
  (hands (vector (%xr-floats 20) (%xr-floats 20)))
  (have (vector nil nil))
  (joints (vector (%xr-floats 208) (%xr-floats 208)))
  (have-joints (vector nil nil))
  (by-hand (vector nil nil))                   ; T: the hand's 20 floats were made from its joints
  (bits (vector 0 0))
  (old-bits (vector 0 0))
  (session :focused)
  (recenters 0)
  (device nil)                                 ; whose session this is: another device starts its count afresh
  (paused nil))                                ; the time scale kept while the menu had the headset, or NIL

(defvar *xr-pause-unfocused* t
  "Whether the scene stands still (TIME-SCALE 0) while the headset is on but not FOCUSED: the system's menu is up, or
   the Guardian.  The headset still shows it; the controllers are the menu's.")

(defvar *xr-recenter-hooks* '()
  "Functions of no arguments called the frame after the user recentred the headset (the space moved under the app).")

(defvar *xr-state* (make-xr-state))

(defun stop-xr ()
  "Let the headset go; RUN-SCENE goes on in the window."
  (when *xr*
    (xr-device-stop *xr*)
    (let ((s *xr-state*))
      (when (and (%xs-paused s) *scene*) (setf (time-scale) (%xs-paused s)))
      (setf *xr* nil (%xs-status s) :idle (%xs-paused s) nil (%xs-session s) :focused)))
  nil)

(defun xr-status () (if *xr* (%xs-status *xr-state*) :idle))
(defun xr-active-p () "Whether a headset is showing the scene (or will be, when back on a head)."
  (and *xr* (member (%xs-status *xr-state*) '(:draw :skip)) t))
(defun xr-session-state () "The headset's session: :FOCUSED, :VISIBLE, ...; :IDLE with none."
  (if (xr-active-p) (%xs-session *xr-state*) :idle))
(defun xr-focused-p () "Whether the headset is showing the scene and the app has its controllers (no system menu up)."
  (and (xr-active-p) (eq (%xs-session *xr-state*) :focused)))
(defun xr-recenters () "How many times the user has recentred the headset in this session." (%xs-recenters *xr-state*))

(defun %xr-session-changes (s)
  "The session's state and recentres read: the scene paused while unfocused, the recentre hooks called."
  (multiple-value-bind (state recenters) (xr-device-session *xr*)
    (let ((state (or state :focused)) (recenters (or recenters 0)))
      (unless (eq (%xs-device s) *xr*)
        (setf (%xs-device s) *xr* (%xs-recenters s) recenters))
      (setf (%xs-session s) state)
      (cond ((and (not (eq state :focused)) *xr-pause-unfocused* (not (%xs-paused s)) *scene*)
             (setf (%xs-paused s) (time-scale) (time-scale) 0))
            ((and (eq state :focused) (%xs-paused s))
             (when *scene* (setf (time-scale) (%xs-paused s)))
             (setf (%xs-paused s) nil)))
      (when (> recenters (%xs-recenters s))
        (setf (%xs-recenters s) recenters)
        (dolist (h *xr-recenter-hooks*) (funcall h))))))

(defun %hand-index (hand)
  (ecase hand ((:left 0) 0) ((:right 1) 1)))

(defparameter *xr-button-bits* '((:primary . 0) (:secondary . 1) (:stick . 2) (:menu . 3) (:trigger . 4) (:grip . 5)))

(defun %hand-bits (h)
  (logior (logand (round (aref h 18)) 15) (if (> (aref h 14) 0.5) 16 0) (if (> (aref h 15) 0.5) 32 0)))

(defun %xr-begin-frame ()
  "RUN-SCENE, first thing each frame: the headset's frame waited for, the eyes and hands read.  The status."
  (let* ((s *xr-state*) (status (xr-device-frame *xr*)))
    (setf (%xs-status s) status)
    (dotimes (i 2) (setf (aref (%xs-old-bits s) i) (aref (%xs-bits s) i)))
    (when (member status '(:draw :skip))
      (%xr-session-changes s)
      (dotimes (i (min 2 (xr-device-eye-count *xr*))) (xr-device-eye *xr* i (aref (%xs-eyes s) i)))
      (dotimes (i 2)
        (let ((h (aref (%xs-hands s) i)) (j (aref (%xs-joints s) i)))
          (setf (aref (%xs-have s) i) (and (xr-device-hand *xr* i h) t)
                (aref (%xs-have-joints s) i) (and (xr-device-hand-joints *xr* i j) t)
                (aref (%xs-by-hand s) i) nil)
          ;; no controller there, the hand itself is: it stands in for one
          (when (and (aref (%xs-have-joints s) i)
                     (not (and (aref (%xs-have s) i) (logbitp 0 (round (aref h 19))))))
            (%hand-from-joints h j i s)
            (setf (aref (%xs-have s) i) t (aref (%xs-by-hand s) i) t))
          (setf (aref (%xs-bits s) i) (if (aref (%xs-have s) i) (%hand-bits h) 0)))))
    status))

;;; ---- bare hands ----------------------------------------------------------------------------------------------------

(defparameter *xr-hand-joints*
  '(:palm :wrist :thumb-metacarpal :thumb-proximal :thumb-distal :thumb-tip
    :index-metacarpal :index-proximal :index-intermediate :index-distal :index-tip
    :middle-metacarpal :middle-proximal :middle-intermediate :middle-distal :middle-tip
    :ring-metacarpal :ring-proximal :ring-intermediate :ring-distal :ring-tip
    :little-metacarpal :little-proximal :little-intermediate :little-distal :little-tip)
  "A hand's joints in OpenXR's order (XR_EXT_hand_tracking).")

(defun %joint-index (joint)
  (if (integerp joint) joint (or (position joint *xr-hand-joints*) (error "no hand joint ~S" joint))))

(declaim (inline %jd))
(defun %jd (j a b)
  "The distance between joints A and B (indices) in J."
  (let ((a (* 8 a)) (b (* 8 b)))
    (sqrt (+ (expt (- (aref j a) (aref j b)) 2) (expt (- (aref j (+ a 1)) (aref j (+ b 1))) 2)
             (expt (- (aref j (+ a 2)) (aref j (+ b 2))) 2)))))

(defun %pinch-of (j)
  "0..1: the thumb's tip to the forefinger's, 1 touching (under 1.5 cm), 0 apart (over 5 cm)."
  (max 0.0 (min 1.0 (/ (- 0.05 (%jd j 5 10)) 0.035))))

(defun %fist-of (j)
  "0..1: the middle, ring and little fingers' tips to the palm, 1 curled in (under 4 cm), 0 open (over 8 cm)."
  (let ((d (/ (+ (%jd j 15 0) (%jd j 20 0) (%jd j 25 0)) 3)))
    (max 0.0 (min 1.0 (/ (- 0.08 d) 0.04)))))

(defun %hand-from-joints (h j i s)
  "H (a hand's 20 floats) from its joints J: grip at the palm, aim from the shoulder through between the thumb's and
   forefinger's knuckles, the pinch as the trigger, a fist as the squeeze."
  (replace h j :start2 0 :end2 7)                                  ; the palm's pose
  (let* ((eye (aref (%xs-eyes s) 0)) (eye1 (aref (%xs-eyes s) 1))
         (head (vec3 (* 0.5 (+ (aref eye 0) (aref eye1 0))) (* 0.5 (+ (aref eye 1) (aref eye1 1)))
                     (* 0.5 (+ (aref eye 2) (aref eye1 2)))))
         (look (quat-rotate (quat (aref eye 3) (aref eye 4) (aref eye 5) (aref eye 6)) (vec3 0 0 -1)))
         (flat (let ((v (vec3 (vx look) 0 (vz look)))) (if (> (vlength-sq v) 1e-8) (vnormalize v) (vec3 0 0 -1))))
         (side (vcross flat (vec3 0 1 0)))                          ; the head's right, level
         (shoulder (v+ (v+ head (v* side (if (= i 0) -0.17 0.17))) (vec3 0 -0.2 0)))
         (origin (vec3 (* 0.5 (+ (aref j (* 8 3)) (aref j (* 8 7)))) (* 0.5 (+ (aref j (+ 1 (* 8 3))) (aref j (+ 1 (* 8 7)))))
                       (* 0.5 (+ (aref j (+ 2 (* 8 3))) (aref j (+ 2 (* 8 7)))))))
         (dir (v- origin shoulder))
         (q (quat-look-rotation (if (> (vlength-sq dir) 1e-8) dir flat))))
    (setf (aref h 7) (vx origin) (aref h 8) (vy origin) (aref h 9) (vz origin)
          (aref h 10) (aref q 0) (aref h 11) (aref q 1) (aref h 12) (aref q 2) (aref h 13) (aref q 3)
          (aref h 14) (%pinch-of j) (aref h 15) (%fist-of j)
          (aref h 16) 0.0 (aref h 17) 0.0 (aref h 18) 0.0 (aref h 19) 3.0))
  h)

(defun %xr-feed-input ()
  "The controllers as gamepad *XR-GAMEPAD*, after the platform's own events."
  (when (and *xr-gamepad* (xr-active-p) (some #'identity (%xs-have *xr-state*)))
    (let* ((s *xr-state*) (l (aref (%xs-hands s) 0)) (r (aref (%xs-hands s) 1))
           (lb (aref (%xs-bits s) 0)) (rb (aref (%xs-bits s) 1)) (buttons '()))
      (flet ((b (on name) (when on (push name buttons))))
        (b (logbitp 0 rb) :a) (b (logbitp 1 rb) :b) (b (logbitp 0 lb) :x) (b (logbitp 1 lb) :y)
        (b (logbitp 5 lb) :left-shoulder) (b (logbitp 5 rb) :right-shoulder)
        (b (logbitp 2 lb) :left-stick) (b (logbitp 2 rb) :right-stick) (b (logbitp 3 (logior lb rb)) :menu))
      (input-gamepad *xr-gamepad*
                     (list :left-x (aref l 16) :left-y (aref l 17) :right-x (aref r 16) :right-y (aref r 17)
                           :left-trigger (aref l 14) :right-trigger (aref r 14) :dpad-x 0.0 :dpad-y 0.0)
                     buttons))))

;;; ---- what scripts read -------------------------------------------------------------------------------------------

(defun %hand (hand) (aref (%xs-hands *xr-state*) (%hand-index hand)))
(defun %live-hand-p (hand) (and (xr-active-p) (aref (%xs-have *xr-state*) (%hand-index hand))))

(defun xr-tracked-p (hand) "Whether HAND (:LEFT or :RIGHT) is there and its place known."
  (and (%live-hand-p hand) (logbitp 0 (round (aref (%hand hand) 19)))))
(defun xr-trigger (hand) (if (%live-hand-p hand) (aref (%hand hand) 14) 0.0))
(defun xr-squeeze (hand) (if (%live-hand-p hand) (aref (%hand hand) 15) 0.0))
(defun xr-stick (hand)
  (if (%live-hand-p hand) (vec2 (aref (%hand hand) 16) (aref (%hand hand) 17)) (vec2 0 0)))

(defun %button-bit (button)
  (or (cdr (assoc button *xr-button-bits*)) (error "no controller button ~S (~{~S~^ ~})" button (mapcar #'car *xr-button-bits*))))
(defun xr-button-held (hand button)
  (logbitp (%button-bit button) (aref (%xs-bits *xr-state*) (%hand-index hand))))
(defun xr-button-down (hand button) "Pressed this frame."
  (let ((i (%hand-index hand)) (bit (%button-bit button)))
    (and (logbitp bit (aref (%xs-bits *xr-state*) i)) (not (logbitp bit (aref (%xs-old-bits *xr-state*) i))))))
(defun xr-button-up (hand button) "Let go this frame."
  (let ((i (%hand-index hand)) (bit (%button-bit button)))
    (and (not (logbitp bit (aref (%xs-bits *xr-state*) i))) (logbitp bit (aref (%xs-old-bits *xr-state*) i)))))

(defun xr-hand-tracking-p (hand)
  "Whether HAND is tracked as a hand (its joints known) -- and, with no controller in it, standing in for one."
  (and (xr-active-p) (aref (%xs-have-joints *xr-state*) (%hand-index hand)) t))

(defun %joint-at (hand joint)
  (let ((j (aref (%xs-joints *xr-state*) (%hand-index hand))))
    (values j (* 8 (%joint-index joint)))))

(defun xr-hand-joint-position (hand joint &optional (rig (find-object-of-type 'xr-rig)))
  "Where HAND's JOINT (a keyword of *XR-HAND-JOINTS*, or its index) is, in the world."
  (multiple-value-bind (j at) (%joint-at hand joint)
    (mat4-point (%rig-pose-matrix rig) (%pose-position j at))))

(defun xr-hand-joint-rotation (hand joint &optional (rig (find-object-of-type 'xr-rig)))
  "How HAND's JOINT is turned, in the world: -Z toward the finger's tip, +Y the back of the hand."
  (multiple-value-bind (j at) (%joint-at hand joint)
    (quat-normalize (quat* (if rig (world-rotation rig) (quat-identity)) (%pose-rotation j at)))))

(defun xr-hand-joint-radius (hand joint)
  (multiple-value-bind (j at) (%joint-at hand joint) (aref j (+ at 7))))

(defun xr-pinch (hand)
  "0..1: how nearly HAND's thumb and forefinger touch (0 when it is not tracked as a hand)."
  (if (xr-hand-tracking-p hand) (%pinch-of (aref (%xs-joints *xr-state*) (%hand-index hand))) 0.0))

(defun xr-fist (hand)
  "0..1: how closed HAND is (0 when it is not tracked as a hand)."
  (if (xr-hand-tracking-p hand) (%fist-of (aref (%xs-joints *xr-state*) (%hand-index hand))) 0.0))

(defun xr-haptic (hand amplitude seconds)
  "Buzz HAND's controller: AMPLITUDE 0..1, for SECONDS."
  (when (xr-active-p) (xr-device-haptic *xr* (%hand-index hand) amplitude seconds)))

(defun xr-eye-count () (if (xr-active-p) (min 2 (xr-device-eye-count *xr*)) 0))
(defun %pose-position (v at) (vec3 (aref v at) (aref v (+ at 1)) (aref v (+ at 2))))
(defun %pose-rotation (v at) (quat (aref v (+ at 3)) (aref v (+ at 4)) (aref v (+ at 5)) (aref v (+ at 6))))
(defun xr-eye-pose (i)
  "(values position rotation) of eye I, in the play area's space."
  (let ((e (aref (%xs-eyes *xr-state*) i))) (values (%pose-position e 0) (quat-normalize (%pose-rotation e 0)))))
(defun xr-eye-fov (i)
  "Eye I's field of view: (values left right up down), radians from its view direction, left and down negative."
  (let ((e (aref (%xs-eyes *xr-state*) i))) (values (aref e 7) (aref e 8) (aref e 9) (aref e 10))))

;;; ---- the rig -----------------------------------------------------------------------------------------------------

(defcomponent xr-rig ()
  ((flat-camera t :documentation "The head's camera draws the window when there is no headset (NIL: another does).")
   (controllers t :documentation "A small box at each controller where it is.")
   (hand-joints :some :documentation "Dots at a bare hand's joints: :SOME (the wrist, the knuckles, the tips), :ALL
    (the 26), or NIL.")
   (joint-dots (vector nil nil) :transient t :accessor %rig-joint-dots)
   (near 0.05) (far 1000.0)
   (head nil :transient t) (left-hand nil :transient t) (right-hand nil :transient t)
   (quieted '() :transient t :documentation "The listeners turned off while the headset is on.")
   (was-active nil :transient t))
  (:documentation "The play area: its origin the floor's centre.  Its head and hands follow the headset's."))

(defun %rig-child (r name make)
  (or (find-child r name) (funcall make)))

(defmethod awake ((r xr-rig))
  (let ((go (game-object-of r)))
    (setf (xr-rig-head r)
          (%rig-child r "Head"
                      (lambda ()
                        (let ((h (make-game-object "Head" :parent go :position (vec3 0 1.6 0)
                                                          :tag (and (xr-rig-flat-camera r) "MainCamera"))))
                          (add-component h 'camera :near (xr-rig-near r) :far (xr-rig-far r)
                                                   :enabled (xr-rig-flat-camera r))
                          (add-component h 'audio-listener :enabled (xr-rig-flat-camera r))
                          h))))
    (flet ((hand (name x)
             (%rig-child r name
                         (lambda ()
                           (let ((h (make-game-object name :parent go :position (vec3 x 1.0 -0.3) :active nil)))
                             (when (xr-rig-controllers r)
                               (let ((box (create-primitive :cube :parent h :scale (vec3 0.05 0.04 0.14)
                                                                  :position (vec3 0 0 0.02) :collider nil
                                                                  :material (make-material :color '(0.15 0.16 0.18)
                                                                                           :specular 0.4))))
                                 (setf (name box) "Controller")))
                             h)))))
      (setf (xr-rig-left-hand r) (hand "Left Hand" -0.2)
            (xr-rig-right-hand r) (hand "Right Hand" 0.2)))))

(defun xr-head (&optional (rig (find-object-of-type 'xr-rig)))
  "The rig's head (a game object): where the headset is, its camera the eyes'."
  (and rig (xr-rig-head rig)))

(defun xr-hand-object (hand &optional (rig (find-object-of-type 'xr-rig)))
  "HAND's game object (:LEFT or :RIGHT): where its controller is held, active only while it is tracked."
  (and rig (if (eql (%hand-index hand) 0) (xr-rig-left-hand rig) (xr-rig-right-hand rig))))

(defun %rig-pose-matrix (rig)
  (if rig (mat4-trs (world-position rig) (world-rotation rig) (vec3 1 1 1)) (mat4-identity)))

(defun xr-hand-position (hand &optional (rig (find-object-of-type 'xr-rig)))
  "Where HAND's controller is held, in the world."
  (mat4-point (%rig-pose-matrix rig) (%pose-position (%hand hand) 0)))
(defun xr-hand-rotation (hand &optional (rig (find-object-of-type 'xr-rig)))
  (quat-normalize (quat* (if rig (world-rotation rig) (quat-identity)) (%pose-rotation (%hand hand) 0))))

(defun xr-aim-ray (hand &optional (rig (find-object-of-type 'xr-rig)))
  "The ray HAND's controller points along, in the world (for pointing, picking, shooting)."
  (let* ((h (%hand hand)) (m (%rig-pose-matrix rig)) (q (quat-normalize (%pose-rotation h 7))))
    (make-ray (mat4-point m (%pose-position h 7)) (mat4-direction m (quat-rotate q (vec3 0 0 -1))))))

(defparameter *some-hand-joints* '(1 3 5 7 10 12 15 17 20 22 25)
  "The wrist, the knuckles and the tips: the joints a rig's HAND-JOINTS :SOME draws.")

(defun %joint-dots (r i)
  "Hand I's dots (a holder under the rig, at its origin, and a sphere for each joint drawn), made when first wanted."
  (or (aref (%rig-joint-dots r) i)
      (let* ((holder (make-game-object (if (= i 0) "Left Hand Joints" "Right Hand Joints") :parent (game-object-of r)
                                                                                         :active nil))
             (m (make-material :color '(0.86 0.78 0.72) :specular 0.2))
             (joints (if (eq (xr-rig-hand-joints r) :all) (loop for k from 0 below 26 collect k) *some-hand-joints*)))
        (setf (aref (%rig-joint-dots r) i)
              (cons holder (loop for k in joints
                                 collect (cons k (create-primitive :sphere :parent holder :collider nil :material m
                                                                           :scale (if (member k '(5 10 15 20 25)) 0.014 0.018)))))))))

(defun %update-hand-look (r i obj by-hand)
  "Hand I drawn as a controller (the box) or, BY-HAND, as dots at its joints."
  (let ((box (find-child obj "Controller")))
    (when (and box (not (eq (not by-hand) (active-self box)))) (set-active box (not by-hand))))
  (when (xr-rig-hand-joints r)
    (if by-hand
        (let ((dots (%joint-dots r i)) (j (aref (%xs-joints *xr-state*) i)))
          (unless (active-self (car dots)) (set-active (car dots) t))
          (dolist (d (cdr dots)) (setf (local-position (cdr d)) (%pose-position j (* 8 (car d))))))
        (let ((dots (aref (%rig-joint-dots r) i)))
          (when (and dots (active-self (car dots))) (set-active (car dots) nil))))))

(defun %update-rig (r active)
  (let ((s *xr-state*) (head (xr-rig-head r)))
    (when active
      ;; the head between the eyes, looking as the left does
      (multiple-value-bind (p0 q0) (xr-eye-pose 0)
        (multiple-value-bind (p1) (if (> (xr-eye-count) 1) (xr-eye-pose 1) p0)
          (setf (local-position head) (v* (v+ p0 p1) 0.5) (local-rotation head) q0)))
      (loop for i from 0 for obj in (list (xr-rig-left-hand r) (xr-rig-right-hand r))
            do (let* ((h (aref (%xs-hands s) i)) (on (and (aref (%xs-have s) i) (logbitp 0 (round (aref h 19))))))
                 (when on
                   (setf (local-position obj) (%pose-position h 0)
                         (local-rotation obj) (quat-normalize (%pose-rotation h 0))))
                 (unless (eq on (active-self obj)) (set-active obj on))
                 (%update-hand-look r i obj (and on (aref (%xs-by-hand s) i))))))
    ;; the ear: the head's while the headset is on, whatever was before when it comes off
    (unless (eq active (xr-rig-was-active r))
      (setf (xr-rig-was-active r) active)
      (let ((mine (get-component head 'audio-listener)))
        (cond (active
               (setf (xr-rig-quieted r) (remove mine (remove-if-not #'enabled (find-objects-of-type 'audio-listener))))
               (dolist (l (xr-rig-quieted r)) (setf (enabled l) nil))
               (when mine (setf (enabled mine) t)))
              (t
               (dolist (l (xr-rig-quieted r)) (unless (destroyed-p (game-object-of l)) (setf (enabled l) t)))
               (setf (xr-rig-quieted r) '())
               (when mine (setf (enabled mine) (xr-rig-flat-camera r)))
               (dolist (obj (list (xr-rig-left-hand r) (xr-rig-right-hand r))) (set-active obj nil))
               (dotimes (i 2) (let ((dots (aref (%rig-joint-dots r) i))) (when dots (set-active (car dots) nil))))))))))

(defun %rigs (scene)
  "SCENE's rigs on active objects -- looked for again only when a component or parent changes, not each frame."
  (let ((rigs (%all-of-type 'xr-rig scene)))
    (remove-if-not (lambda (r) (let ((go (game-object-of r)))
                                  (and go (not (%component-destroyed r)) (not (destroyed-p go)) (active-p go))))
                   rigs)))

(defvar *xr-rig-hooks* '()
  "Functions of (scene) run each frame just after the rigs' heads and hands are posed, before any UPDATE: grabbing,
   pointing.")

(defun %update-rigs (scene)
  (let ((active (xr-active-p)))
    (dolist (r (%rigs scene))
      (when (and (enabled r) (xr-rig-head r)) (%update-rig r active))))
  (dolist (h *xr-rig-hooks*) (funcall h scene)))

(pushnew '%update-rigs *frame-hooks*)

;;; ---- drawing the eyes --------------------------------------------------------------------------------------------

(defun %xr-render (scene)
  "Each eye drawn from the rig's head camera (or the main camera, with no rig), then the frame handed over."
  (let* ((*scene* scene) (rig (first (%rigs scene)))
         (cam (or (and rig (xr-rig-head rig) (get-component (xr-rig-head rig) 'camera)) (main-camera scene)))
         (base (%rig-pose-matrix rig)))
    (when cam
      (dotimes (i (xr-eye-count))
        (let ((backend (xr-device-eye-backend *xr* i)))
          (when backend
            (multiple-value-bind (p q) (xr-eye-pose i)
              (multiple-value-bind (l r u d) (xr-eye-fov i)
                (let ((world (mat4* base (mat4-trs p q (vec3 1 1 1)))))
                  (let ((*render-eye* (list :camera cam :view (mat4-inverse world) :position (mat4-point world (vec3 0 0 0))
                                            :projection (mat4-fov l r u d (camera-near cam) (camera-far cam)))))
                    (render-scene backend scene)))))))))
    (xr-device-frame-end *xr*)))

;;; ---- a headset with no hardware ----------------------------------------------------------------------------------

(defclass simulated-xr-device (xr-device)
  ((width :initarg :width :initform 96) (height :initarg :height :initform 96)
   (fov :initarg :fov :initform (list -0.9076 0.7330 0.8203 -0.8901) :documentation "The left eye's l r u d.")
   (ipd :initarg :ipd :initform 0.064)
   (head-position :initarg :head-position :initform (vec3 0 1.6 0) :accessor sim-xr-head-position)
   (head-rotation :initarg :head-rotation :initform (quat-identity) :accessor sim-xr-head-rotation)
   (hands :initform (vector (%xr-floats 20) (%xr-floats 20)) :reader %sim-hands)
   (bare :initform (vector nil nil) :reader %sim-bare :documentation "Per hand: NIL, or (pinch fist) -- a bare hand.")
   (backends :initform (vector nil nil) :reader %sim-backends)
   (status :initarg :status :initform :draw :accessor sim-xr-status :documentation "What the next frame says.")
   (script :initarg :script :initform nil :accessor sim-xr-script
           :documentation "A function of (device frame-number) called as each frame begins: move the head, the hands.")
   (frames :initform 0 :accessor sim-xr-frames)
   (haptics :initform '() :accessor sim-xr-haptics :documentation "(hand amplitude seconds), latest first.")
   (stopped :initform nil :accessor %sim-stopped)
   (focused :initform t :accessor sim-xr-focused :documentation "NIL: the system's menu is up (the session VISIBLE).")
   (recenters :initform 0 :accessor %sim-recenters)))

(defun sim-xr-recenter (d) "The user recentres D." (incf (%sim-recenters d)))

(defmethod xr-device-session ((d simulated-xr-device))
  (values (if (sim-xr-focused d) :focused :visible) (%sim-recenters d)))

(defun make-simulated-xr-device (&rest keys &key width height fov ipd head-position head-rotation status script)
  "A headset that is not there: each eye WIDTH x HEIGHT, drawn by the rasterizer (SIM-XR-BACKEND), its head where
   SIM-XR-HEAD-POSITION and -ROTATION say, its controllers SIM-XR-SET-HAND's.  SCRIPT moves them each frame."
  (declare (ignore width height fov ipd head-position head-rotation status script))
  (apply #'make-instance 'simulated-xr-device keys))

(defun sim-xr-hand (dev i) (aref (%sim-hands dev) i))

(defun sim-xr-set-hand (dev hand &key position rotation aim-rotation (trigger nil tp) (squeeze nil sp) stick buttons
                                      (tracked t) (bare nil bp) (pinch nil pp) (fist nil fp))
  "Put HAND (:LEFT or :RIGHT) at POSITION, turned ROTATION (its aim the same, or AIM-ROTATION), with TRIGGER, SQUEEZE
   (0..1), STICK (a vec2), BUTTONS (a list of :PRIMARY :SECONDARY :STICK :MENU) held.  TRACKED NIL: it is gone.
   BARE T: no controller in it, the hand tracked as a hand -- its palm at POSITION, fingers ahead (-Z) and the back
   up when not turned, PINCH and FIST 0..1; BARE NIL: a controller again."
  (let ((i (%hand-index hand)))
    (when bp (setf (aref (%sim-bare dev) i) (and bare (list 0.0 0.0))))
    (let ((b (aref (%sim-bare dev) i)))
      (when (and b pp) (setf (first b) (f pinch)))
      (when (and b fp) (setf (second b) (f fist)))))
  (let ((h (sim-xr-hand dev (%hand-index hand))))
    (when position (replace h position) (replace h position :start1 7))
    (when rotation (replace h rotation :start1 3) (replace h rotation :start1 10))
    (when aim-rotation (replace h aim-rotation :start1 10))
    (when tp (setf (aref h 14) (f trigger)))
    (when sp (setf (aref h 15) (f squeeze)))
    (when stick (setf (aref h 16) (vx stick) (aref h 17) (vy stick)))
    (setf (aref h 18) (f (loop for b in buttons sum (ash 1 (%button-bit b)))))
    (setf (aref h 19) (if (and tracked (not (aref (%sim-bare dev) (%hand-index hand)))) 3.0 0.0))
    h))

(defparameter *sim-hand-skeleton*
  ;; a right hand's joints, in its own space (metres): the palm at the origin, the fingers along -Z, the back +Y, the
  ;; thumb toward -X.  A left hand's mirror it in X.  xrsim's (vessel host/xrsim) is the same.
  #(( 0      0      0     ) ( 0      0      0.07 )
    (-0.02  -0.01   0.045 ) (-0.04  -0.015  0.015) (-0.055 -0.02  -0.015) (-0.065 -0.022 -0.04 )
    (-0.018  0      0.05  ) (-0.022  0     -0.035) (-0.024  0     -0.075) (-0.025  0     -0.1  ) (-0.026  0     -0.12 )
    ( 0      0      0.05  ) (-0.002  0     -0.04 ) (-0.003  0     -0.085) (-0.003  0     -0.112) (-0.003  0     -0.135)
    ( 0.017  0      0.05  ) ( 0.018  0     -0.035) ( 0.02   0     -0.075) ( 0.021  0     -0.1  ) ( 0.022  0     -0.12 )
    ( 0.032  0      0.045 ) ( 0.035 -0.003 -0.025) ( 0.038 -0.004 -0.055) ( 0.04  -0.005 -0.075) ( 0.041 -0.005 -0.092)))

(defun %sim-joint-offset (k pinch fist)
  "Joint K of a right hand, PINCH and FIST bending the fingers: the thumb's and forefinger's ends meet at a pinch, the
   other three fingers curl into the palm in a fist."
  (let ((o (apply #'vec3 (aref *sim-hand-skeleton* k))))
    (cond ((member k '(5 10)) (vlerp o (vec3 -0.05 -0.035 -0.07) pinch))
          ((member k '(4 9)) (vlerp o (v* (v+ o (vec3 -0.05 -0.035 -0.07)) 0.5) pinch))
          ((<= 13 k 25)
           (case (mod (- k 11) 5)
             (2 (vlerp o (vec3 (vx o) -0.02 -0.05) fist))
             (3 (vlerp o (vec3 (vx o) -0.035 -0.03) fist))
             (4 (vlerp o (vec3 (vx o) -0.04 0.0) fist))
             (t o)))
          (t o))))

(defmethod xr-device-hand-joints ((d simulated-xr-device) i into)
  (let ((b (aref (%sim-bare d) i)) (h (sim-xr-hand d i)))
    (when b
      (let ((p (%pose-position h 0)) (q (quat-normalize (%pose-rotation h 0))))
        (dotimes (k 26 into)
          (let* ((o (%sim-joint-offset k (first b) (second b)))
                 (w (v+ p (quat-rotate q (vec3 (if (= i 0) (- (vx o)) (vx o)) (vy o) (vz o)))))
                 (at (* 8 k)))
            (replace into w :start1 at)
            (replace into q :start1 (+ at 3))
            (setf (aref into (+ at 7)) (if (member k '(5 10 15 20 25)) 0.008 0.01))))))))

(defmethod initialize-instance :after ((d simulated-xr-device) &key)
  (dotimes (i 2)
    (let ((h (sim-xr-hand d i)))
      (setf (aref h 6) 1.0 (aref h 13) 1.0 (aref h 19) 3.0
            (aref h 0) (if (= i 0) -0.2 0.2) (aref h 1) 1.1 (aref h 2) -0.3
            (aref h 7) (aref h 0) (aref h 8) 1.1 (aref h 9) -0.3))))

(defmethod xr-device-frame ((d simulated-xr-device))
  (when (%sim-stopped d) (return-from xr-device-frame :exit))
  (when (sim-xr-script d) (funcall (sim-xr-script d) d (sim-xr-frames d)))
  (incf (sim-xr-frames d))
  (sim-xr-status d))

(defmethod xr-device-eye ((d simulated-xr-device) i into)
  (with-slots (width height fov ipd head-position head-rotation) d
    (let ((p (v+ head-position (quat-rotate head-rotation (vec3 (* (if (= i 0) -0.5 0.5) ipd) 0 0))))
          (q (quat-normalize head-rotation)))
      (destructuring-bind (l r u dn) fov
        (replace into p) (replace into q :start1 3)
        (if (= i 0)
            (setf (aref into 7) (f l) (aref into 8) (f r))
            (setf (aref into 7) (f (- r)) (aref into 8) (f (- l))))     ; the right eye: the left's mirrored
        (setf (aref into 9) (f u) (aref into 10) (f dn) (aref into 11) (f width) (aref into 12) (f height)))
      into)))

(defmethod xr-device-hand ((d simulated-xr-device) i into)
  (replace into (sim-xr-hand d i)))

(defun sim-xr-backend (dev i)
  "Eye I's raster backend: what was drawn for it last."
  (or (aref (%sim-backends dev) i)
      (setf (aref (%sim-backends dev) i) (make-raster-backend (slot-value dev 'width) (slot-value dev 'height)))))

(defmethod xr-device-eye-backend ((d simulated-xr-device) i) (sim-xr-backend d i))
(defmethod xr-device-haptic ((d simulated-xr-device) i amplitude seconds)
  (push (list (if (= i 0) :left :right) amplitude seconds) (sim-xr-haptics d))
  t)
(defmethod xr-device-stop ((d simulated-xr-device)) (setf (%sim-stopped d) t))
