;;;; playground.lisp -- stage's demo: a small physics playground walked through in the first person.
;;;;
;;;;   click         hold the pointer (look with the mouse); click again to throw a ball     Esc  let it go
;;;;   W A S D       walk          Space  jump          a game controller: sticks walk and look, A jumps, RB throws
;;;;   on glass      the left thumb walks (drag from where it lands), the right looks; tap right to throw, left to jump
;;;;
;;;; A stack of crates to knock down, balls that bounce and knock as they hit, a lift that rides up and
;;;; down on an animation clip and carries what is on it, a goal that counts the balls thrown into it, a fountain,
;;;; a glowing ring, three kinds of light, fog, and a map in the corner (a second camera).  Every part of stage in one
;;;; scene: components, routines, physics, the character controller, triggers, animation, tweens, particles, audio,
;;;; cameras and lights.
;;;;
;;;;   (stage-demo:make-playground)                  the scene (current), on any platform
;;;;   (stage-demo:main)                             kiln's: the window, then the loop (:TOUCH T on a phone)

(defpackage #:stage-demo
  (:use #:cl #:stage)
  (:export #:make-playground #:main #:player #:ball #:goal #:*score*))

(in-package #:stage-demo)

(defvar *score* 0 "Balls in the goal.")
(defvar *hit* nil) (defvar *throw* nil) (defvar *chime* nil)

(defun sounds ()
  (setf *hit* (noise-clip :seconds 0.15 :decay 14.0) *throw* (pluck-clip 660 :seconds 0.2)
        *chime* (pluck-clip 1320 :seconds 0.6)))

;;; ---- the player: a character controller, a camera on it, mouse or stick look ------------------------------------

(defcomponent player ()
  ((speed 5.0) (jump 5.5) (look-speed 0.0025) (pad-look 2.4)
   (touch nil :documentation "Steered by thumbs on the glass (a phone).")
   (snap-turn (rad 30) :documentation "In a headset: the right stick turns by this much a flick (smooth turning sickens).")
   (snapped nil :transient t) (yaw 0.0 :transient t) (pitch 0.0 :transient t) (fall 0.0 :transient t) (ball nil)))

(defun player-camera (p)
  "What the player sees with: the headset's head, while one is on; else the eye."
  (or (and (xr-active-p) (xr-head)) (find-child p "Eye")))

(defun touch-controls ()
  "(values walk look throw jump) from the fingers on the glass: WALK a vec2 stick (-1..1, +y forward) from the left
   thumb's drag, LOOK the right thumb's movement in pixels, THROW / JUMP a quick tap on the right / left."
  (let ((half (/ (max 1 (screen-width)) 2)) (walk (vec2 0 0)) (look (vec2 0 0)) throw jump)
    (dolist (tc (touches))
      (let* ((left (< (vx (touch-start-position tc)) half))
             (drag (v- (touch-position tc) (touch-start-position tc)))
             (tap (and (eq (touch-phase tc) :ended) (< (vlength drag) 12))))
        (cond ((and left tap) (setf jump t))
              (left (setf walk (vclamp-length (vec2 (/ (vx drag) 80.0) (/ (vy drag) -80.0)) 1.0)))
              (tap (setf throw t))
              (t (setf look (v+ look (touch-delta tc)))))))
    (values walk look throw jump)))

(defmethod start ((p player))
  (setf (player-yaw p) (nth-value 1 (quat-to-euler (world-rotation p)))))

(defmethod update ((p player))
  (if (xr-active-p) (update-in-headset p) (update-flat p)))

(defun update-in-headset (p)
  "In a headset: the head looks (no pitch to steer); the left stick walks where the head faces, the right flicks a turn,
   A jumps, the right trigger throws from the right hand."
  (let ((dt (delta-time)) (cc (get-component p 'character-controller)) (turn (vx (xr-stick :right))))
    (cond ((< (abs turn) 0.3) (setf (player-snapped p) nil))
          ((and (> (abs turn) 0.7) (not (player-snapped p)))
           (setf (player-snapped p) t)
           (decf (player-yaw p) (* (signum turn) (player-snap-turn p)))))
    (setf (local-rotation p) (quat-axis-angle (vec3 0 1 0) (player-yaw p)))
    (let* ((look (forward (xr-head))) (ahead (vnormalize (vec3 (vx look) 0 (vz look))))
           (side (vcross ahead (vec3 0 1 0)))
           (stick (vclamp-length (vec2 (axis :horizontal) (axis :vertical)) 1.0))
           (move (v* (v+ (v* side (vx stick)) (v* ahead (vy stick))) (player-speed p))))
      (if (is-grounded cc)
          (setf (player-fall p) (if (button-down :jump) (player-jump p) -1.0))
          (decf (player-fall p) (* 9.81 dt)))
      (setf (vy move) (player-fall p))
      (move cc (v* move dt)))
    (when (xr-button-down :right :trigger)
      (let ((ray (xr-aim-ray :right)))
        (throw-ball p :from (v+ (ray-origin ray) (v* (ray-direction ray) 0.25)) :toward (ray-direction ray))
        (xr-haptic :right 0.5 0.06)))))

(defun update-flat (p)
  (multiple-value-bind (walk look throw jump) (if (player-touch p) (touch-controls) (values (vec2 0 0) (vec2 0 0)))
  (let ((dt (delta-time)) (cc (get-component p 'character-controller)))
    ;; LOOK: the mouse while the pointer is held, the right stick and the right thumb always
    (decf (player-yaw p) (* 2 (player-look-speed p) (vx look)))
    (decf (player-pitch p) (* 2 (player-look-speed p) (vy look)))
    (when (cursor-locked)
      (let ((d (mouse-delta)))
        (decf (player-yaw p) (* (player-look-speed p) (vx d)))
        (decf (player-pitch p) (* (player-look-speed p) (vy d)))))
    (decf (player-yaw p) (* dt (player-pad-look p) (gamepad-axis :right-x)))
    (incf (player-pitch p) (* dt (player-pad-look p) (gamepad-axis :right-y)))
    (setf (player-pitch p) (clampf (player-pitch p) -1.45 1.45))
    (setf (local-rotation p) (quat-axis-angle (vec3 0 1 0) (player-yaw p))
          (local-rotation (player-camera p)) (quat-axis-angle (vec3 1 0 0) (player-pitch p)))
    ;; WALK: the virtual axes (keys and the left stick), along where the player faces, level
    (let* ((input (vclamp-length (vec3 (+ (axis :horizontal) (vx walk)) 0 (- (+ (axis :vertical) (vy walk)))) 1.0))
           (move (v* (quat-rotate (local-rotation p) input) (player-speed p))))
      (if (is-grounded cc)
          (setf (player-fall p) (if (or jump (button-down :jump)) (player-jump p) -1.0))
          (decf (player-fall p) (* 9.81 dt)))
      (setf (vy move) (player-fall p))
      (let ((flags (move cc (v* move dt))))
        (when (and (member :above flags) (plusp (player-fall p))) (setf (player-fall p) 0.0))))
    ;; THE POINTER: a click holds it, Esc lets it go; held, a click throws
    (cond ((key-down :escape) (setf (cursor-locked) nil))
          ((and (mouse-button-down :left) (not (cursor-locked))) (setf (cursor-locked) t))
          ((or throw (and (mouse-button-down :left) (cursor-locked)) (gamepad-button-down :right-shoulder))
           (throw-ball p))))))

(defun throw-ball (p &key from toward)
  "A ball from FROM along TOWARD (a direction): the eye's, a metre ahead, unless given."
  (let* ((eye (player-camera p))
         (toward (or toward (forward eye)))
         (from (or from (v+ (world-position eye) toward)))
         (ball (instantiate (player-ball p) :position from)))
    (add-force (get-component ball 'rigidbody) (v* toward 14.0) :velocity-change)
    (play-clip-at-point *throw* from :volume 0.4)))

;;; ---- a ball: a knock when it hits something hard enough -----------------------------------------------------------

(defcomponent ball () ((life 20.0)))

(defmethod start ((b ball)) (destroy (game-object-of b) (ball-life b)))

(defmethod on-collision-enter ((b ball) collision)
  (let ((speed (vlength (collision-relative-velocity collision))))
    (when (> speed 2.5)
      (let ((src (get-component b 'audio-source)))
        (when src (play-one-shot src *hit* (min 1.0 (/ speed 12))))))))

;;; ---- the goal: a trigger that counts balls, and flashes ----------------------------------------------------------

(defcomponent hop () () (:documentation "Pointed at and clicked in a headset: a hop."))

(defmethod on-pointer-click ((h hop) hand hit)
  (declare (ignore hit))
  (let ((rb (get-component h 'rigidbody)))
    (when rb (add-force rb (vec3 0 5 0) :velocity-change) (xr-haptic hand 0.4 0.05))))

(defcomponent goal () ((flash nil :transient t)))

(defmethod on-trigger-enter ((g goal) other)
  (when (get-component other 'ball)
    (incf *score*)
    (format t "~&stage-demo: goal! ~D~%" *score*) (finish-output)
    (publish :goal *score*)
    (let ((src (get-component g 'audio-source))) (when src (play-one-shot src *chime*)))
    (let ((mat (mesh-renderer-material (get-component (find-child g "Ring") 'mesh-renderer))))
      (when (goal-flash g) (stop-routine (goal-flash g)))
      (setf (material-emission mat) (vec3 0.2 1.0 0.4))
      (setf (goal-flash g) (tween g 0.8 (lambda (v) (setf (material-emission mat) v))
                                  (vec3 0.2 1.0 0.4) (vec3 0.05 0.2 0.1) :ease :out-cubic)))))

;;; ---- the scene ---------------------------------------------------------------------------------------------------

(defun crate-texture ()
  (texture-from-function 64 64 (lambda (x y)
                                 (let ((edge (min x y (- 63 x) (- 63 y))))
                                   (cond ((< edge 4) (values 120 84 48))
                                         ((< (abs (- x y)) 3) (values 150 108 62))
                                         ((< (abs (- x (- 63 y))) 3) (values 150 108 62))
                                         (t (let ((v (+ 170 (* 20 (sin (* 0.7 y)))))) (values (round v) (round (* 0.72 v)) (round (* 0.45 v))))))))
                         :name "crate"))

(defun box (name position size material &key (mass nil) euler (parent nil))
  "A box SIZE (a vec3) at POSITION: solid, and a rigidbody of MASS if given."
  (let ((go (create-primitive :cube :position position :scale size :euler euler :material material :parent parent)))
    (setf (name go) name)
    (when mass (add-component go 'rigidbody :mass mass))
    go))

(defun make-playground (&key (minimap t) touch (vr t))
  "The playground scene, made current.  VR: a headset rig on the player (used only while a headset is on)."
  (setf *score* 0)
  (sounds)
  (let ((scene (make-scene "Playground" :ambient (vec3 0.22 0.24 0.3) :clear-color (vec3 0.36 0.5 0.66))))
    (setf (scene-fog scene) (list 25.0 70.0 (vec3 0.36 0.5 0.66)))
    ;; LIGHT: the sun, a warm lamp by the stack, a cool one by the goal, a spot on the lift
    (let ((sun (make-game-object "Sun")))
      (setf (world-rotation sun) (quat-look-rotation (vec3 -0.4 -1.0 -0.3)))
      (add-component sun 'light :color (vec3 1.0 0.95 0.85) :intensity 1.0))
    (add-component (make-game-object "Lamp" :position (vec3 -6 2.5 -4)) 'light :kind :point :color (vec3 1 0.6 0.3)
                   :intensity 2.0 :range 9)
    (add-component (make-game-object "Goal light" :position (vec3 7 3 -9)) 'light :kind :point
                   :color (vec3 0.4 0.7 1.0) :intensity 2.0 :range 8)
    (let ((spot (make-game-object "Spot" :position (vec3 8 8 3))))
      (look-at spot (vec3 8 0 3) (vec3 0 0 -1))
      (add-component spot 'light :kind :spot :intensity 3.0 :range 14 :spot-angle (rad 40)))
    ;; THE GROUND and its walls
    (create-primitive :plane :scale 4 :material (make-material :texture (checker-texture :size 128 :squares 2
                                                                                       :a '(120 150 120) :b '(96 124 98))
                                                               :tiling (vec2 20 20) :specular 0.05))
    (let ((wall (make-material :color '(0.75 0.72 0.68) :specular 0.1)))
      (box "North wall" (vec3 0 1.5 -20) (vec3 40 3 1) wall)
      (box "South wall" (vec3 0 1.5 20) (vec3 40 3 1) wall)
      (box "West wall" (vec3 -20 1.5 0) (vec3 1 3 40) wall)
      (box "East wall" (vec3 20 1.5 0) (vec3 1 3 40) wall)
      (box "Ramp" (vec3 -10 0.8 6) (vec3 4 0.4 8) wall :euler (list (rad 12) 0 0)))
    ;; A STACK of crates, a pyramid, to knock down
    (let ((crate (make-material :texture (crate-texture) :specular 0.1)))
      (loop for row from 0 below 4
            do (loop for k from 0 below (- 4 row)
                     do (box "Crate" (vec3 (+ -7.5 (* 1.02 k) (* 0.51 row)) (+ 0.5 row) -6) (vec3 1 1 1) crate :mass 1.0))))
    ;; THE LIFT: a kinematic slab riding up and down on an animation clip; it carries what is on it
    (let ((lift (box "Lift" (vec3 8 0.25 3) (vec3 3 0.5 3) (make-material :color '(0.9 0.75 0.3) :specular 0.4))))
      (add-component lift 'rigidbody :is-kinematic t)
      (let ((clip (make-clip "ride" (list (make-track "" :position
                                                      (make-curve (list (list 0 (vec3 8 0.25 3)) (list 1 (vec3 8 0.25 3))
                                                                        (list 3 (vec3 8 3.5 3)) (list 4 (vec3 8 3.5 3))
                                                                        (list 6 (vec3 8 0.25 3)))
                                                                  :kind :vector)))
                             :wrap :loop)))
        (add-component lift 'animation :clips (list clip))))
    ;; THE GOAL: a ring on a post, a trigger inside it
    (let ((goal (make-game-object "Goal" :position (vec3 7 2.5 -12))))
      (add-component goal 'sphere-collider :radius 1.0 :is-trigger t)
      (add-component goal 'goal)
      (add-component goal 'audio-source :spatial t)
      (let ((ring (create-primitive :torus :parent goal :collider nil :euler (list (rad 90) 0 0) :scale 2.4
                                           :material (make-material :color '(0.3 0.9 0.5) :emission '(0.05 0.2 0.1)))))
        (setf (name ring) "Ring"))
      (box "Post" (vec3 7 0.8 -12.6) (vec3 0.3 1.6 0.3) (make-material :color '(0.5 0.5 0.55))))
    ;; A GLOWING RING over the middle, turning and bobbing (routines and tweens)
    (let ((halo (create-primitive :torus :position (vec3 0 4 -2) :collider nil :euler (list (rad 75) 0 0)
                                         :material (make-material :color '(1 0.8 0.5) :emission '(1.2 0.8 0.3)))))
      (setf (name halo) "Halo")
      (start-routine halo (each-frame (lambda (dt) (rotate halo (vec3 0 1 0) (* 0.8 dt) :space :world))))
      (tween-local-position halo (vec3 0 4.6 -2) 1.6 :ease :in-out-sine :loops -1 :ping-pong t))
    ;; A FOUNTAIN
    (let ((fountain (make-game-object "Fountain" :position (vec3 -6 0.1 8))))
      (add-component fountain 'particle-system :rate 60 :lifetime '(1.2 1.8) :speed '(4.5 6.0) :size '(0.08 0.16)
                                               :shape '(:cone 8 0.1) :gravity 1.0
                                               :colors (list (list 0 (vec4 0.6 0.8 1.0 0.9)) (list 1 (vec4 0.4 0.6 1.0 0.0))))
      (create-primitive :cylinder :parent fountain :position (vec3 0 0.1 0) :scale (vec3 1.4 0.2 1.4)
                                  :material (make-material :color '(0.6 0.6 0.65))))
    ;; SOME BALLS lying about
    (dotimes (i 5)
      (let ((s (create-primitive :sphere :position (vec3 (- (* 2 i) 4) (+ 2 i) 4)
                                         :material (make-material :color (list 0.9 (* 0.18 i) 0.3) :specular 0.6
                                                                  :shininess 48))))
        (setf (collider-bounciness (get-component s 'sphere-collider)) 0.6)
        (add-component s 'rigidbody :mass 0.5)
        (add-component s 'xr-grabbable :reach 4.0)     ; in a headset: the grip takes it, from 4 m it comes to the hand
        (add-component s 'hop)))
    ;; THE PLAYER, with its eye (the main camera, and the ear)
    (let* ((ball (make-ball-prefab))
           (player (make-game-object "Player" :position (vec3 0 1.0 12) :tag "Player")))
      (add-component player 'character-controller :radius 0.4 :height 1.8)
      (add-component player 'player :ball ball :touch touch)
      (let ((eye (make-game-object "Eye" :parent player :position (vec3 0 0.7 0) :tag "MainCamera")))
        (add-component eye 'camera :fov (rad 70) :far 200)
        (add-component eye 'audio-listener))
      ;; ITS HEADSET RIG: the play area's floor at the player's feet; the window's eye stays the main camera
      (when vr
        (let ((rig (make-game-object "XR Rig" :parent player :position (vec3 0 -0.9 0))))
          (add-component rig 'xr-rig :flat-camera nil)
          (add-component rig 'xr-pointer :hand :left))))   ; the left hand points; its trigger makes a ball hop
    ;; THE MAP: looking straight down, top right
    (when minimap
      (let ((map (make-game-object "Map camera" :position (vec3 0 40 0))))
        (look-at map (vec3 0 0 0) (vec3 0 0 -1))
        (add-component map 'camera :orthographic t :ortho-size 21 :depth 1 :viewport (vec4 0.76 0.02 0.22 0.3)
                                   :clear-color (vec3 0.1 0.12 0.16))))
    scene))

(defun make-ball-prefab ()
  "What a throw makes: a bouncing ball with a knock -- a prefab, out of the scene."
  (let ((ball (create-primitive :sphere :scene nil :scale 0.35
                                        :material (make-material :color '(1 0.95 0.9) :specular 0.8 :shininess 64))))
    (setf (name ball) "Ball")
    (add-component ball 'rigidbody :mass 0.4)
    (setf (collider-bounciness (get-component ball 'sphere-collider)) 0.55)
    (add-component ball 'audio-source :spatial t)
    (add-component ball 'ball)
    ball))

;;; ---- on kiln -----------------------------------------------------------------------------------------------------

(defun main (&key touch (scene :playground) vr)
  "The playground in kiln's window (stage/kiln loaded): until the window closes.  TOUCH: thumbs on the glass.
   SCENE :GPU-CHECK draws demo/gpu-check.lisp's scene instead, :STORYBOOK demo/storybook.lisp's.  VR: in a headset, when there is one (kiln-xr)."
  (uiop:symbol-call (quote #:stage-kiln) (quote #:start-kiln))
  (let ((in-headset (and vr (funcall (find-symbol "START-KILN-XR" '#:stage-kiln)
                                     :name (if (eq scene :storybook) "stage storybook" "stage playground")))))
    (format t (cond ((eq scene :storybook)
                     (cond (in-headset "~&stage-demo: the storybook -- a trigger points and presses, the grip takes, ~
                                        the left stick teleports, the right turns~%")
                           (touch "~&stage-demo: the storybook -- the left thumb walks, the right looks, tap a button; ~
                                   the top corners go to the last or next station~%")
                           (t "~&stage-demo: the storybook -- WASD walk, click to hold the pointer, 1-9 0 Y-P V go to a ~
                               station, E presses, F shows the numbers~%")))
                    (in-headset "~&stage-demo: in the headset -- left stick walks, right stick turns, A jumps, trigger throws~%")
                    (touch "~&stage-demo: the left thumb walks, the right one looks; tap right to throw, left to jump~%")
                    (t "~&stage-demo: click to hold the pointer, WASD to walk, Space to jump, click to throw~%"))))
  (finish-output)
  (run-scene (case scene
               (:gpu-check (gpu-check-scene))
               (:storybook (funcall 'make-storybook :touch touch :vr vr))
               (t (make-playground :touch touch)))))
