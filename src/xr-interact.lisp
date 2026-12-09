;;;; xr-interact.lisp -- what a player does with their hands in a headset: take hold of things and throw them, point
;;;; at things and press them, and get about the scene.
;;;;
;;;;   (add-component cup 'xr-grabbable)        the grip takes it when the hand is at it; let go, it keeps the hand's
;;;;                                            speed (with a rigidbody: thrown)
;;;;   (add-component rig-object 'xr-pointer)   a beam from the right controller; what it rests on hears
;;;;                                            ON-POINTER-ENTER / -EXIT, and the trigger's ON-POINTER-DOWN / -UP /
;;;;                                            -CLICK
;;;;   (add-component rig-object 'xr-locomotion :move :teleport)
;;;;                                            the left stick walks (:SMOOTH) or aims a teleport (:TELEPORT), the
;;;;                                            right one turns (:SNAP, :SMOOTH)
;;;;
;;;; THE EVENTS go to every component of the object concerned that has a method for them (SEND-MESSAGE), and up its
;;;; parents until one answers: (defmethod on-grab ((d door-handle) hand) ...) -- HAND :LEFT or :RIGHT.  ON-GRAB and
;;;; ON-RELEASE go to the grabbable's object; the pointer's to the object its beam rests on, ON-POINTER-CLICK with the
;;;; RAYCAST-HIT as well.
;;;;
;;;; In the frame: the rig's hands are posed, then (before any UPDATE) the grips and triggers are read here, so an
;;;; UPDATE sees (XR-HELD :RIGHT) and a pointer's hit for this frame; what is held is put at its hand again after
;;;; LATE-UPDATE, so it stays in the hand however the rig moved.

(in-package #:stage)

(defexport xr-grabbable xr-grabbable-grab-button xr-grabbable-snap xr-grabbable-throw xr-grabbable-throw-scale
  xr-grabbable-reach xr-grabbable-haptic xr-grabbable-hand
  xr-held xr-grab xr-release on-grab on-release *xr-grab-radius*
  xr-pointer xr-pointer-hand xr-pointer-button xr-pointer-max-distance xr-pointer-layer-mask xr-pointer-beam
  xr-pointer-color xr-pointer-hit xr-pointer-target
  on-pointer-enter on-pointer-exit on-pointer-down on-pointer-up on-pointer-click
  xr-locomotion xr-locomotion-move xr-locomotion-move-hand xr-locomotion-speed xr-locomotion-turn
  xr-locomotion-turn-hand xr-locomotion-snap-angle xr-locomotion-turn-speed xr-locomotion-teleport-speed
  xr-locomotion-max-slope xr-locomotion-teleport-target xr-teleport xr-turn)

(defgeneric on-grab (component hand) (:documentation "HAND (:LEFT or :RIGHT) took hold of this object."))
(defgeneric on-release (component hand) (:documentation "HAND let this object go."))
(defgeneric on-pointer-enter (component hand) (:documentation "HAND's pointer came to rest on this object."))
(defgeneric on-pointer-exit (component hand) (:documentation "HAND's pointer left this object."))
(defgeneric on-pointer-down (component hand) (:documentation "HAND's pointer button went down on this object."))
(defgeneric on-pointer-up (component hand) (:documentation "HAND's pointer button came up, having gone down here."))
(defgeneric on-pointer-click (component hand hit)
  (:documentation "HAND's pointer button went down and came up on this object; HIT the RAYCAST-HIT it came up at."))

(defun %send-up (go message &rest args)
  "MESSAGE to GO's components, then its parent's, ... until something answers.  How many answered."
  (loop for o = go then (let ((p (transform-parent (%tr o)))) (and p (game-object-of p)))
        while (and o (not (destroyed-p o)))
        do (let ((n (apply #'send-message o message args))) (when (plusp n) (return n)))
        finally (return 0)))

(defun %under-p (go root)
  "Whether GO is ROOT or under it."
  (loop for o = go then (let ((p (transform-parent (%tr o)))) (and p (game-object-of p)))
        while o thereis (eq o root)))

(defun %own-p (go rig-object)
  "Whether GO is the player's own: the rig's object, under it, or what carries it (a character's capsule)."
  (or (%under-p go rig-object) (%under-p rig-object go)))

(defun %xr-rig (scene) (first (%rigs scene)))

(defun %hand-pose (hand rig)
  "HAND's grip, in the world: position and rotation."
  (let ((obj (xr-hand-object hand rig)))
    (values (world-position obj) (world-rotation obj))))

;;; ---- taking hold -------------------------------------------------------------------------------------------------

(defvar *xr-grab-radius* 0.08 "How near (metres) a hand's grip must be to a grabbable's collider to take it.")

(defcomponent xr-grabbable ()
  ((grab-button :grip :documentation ":GRIP or :TRIGGER: held, the hand holds it.")
   (snap nil :documentation "T: held at the grip, turned as the hand is; NIL: as it was when taken.")
   (throw t :documentation "Let go, a rigidbody keeps the hand's speed and spin.")
   (throw-scale 1.0 :documentation "The speed it is thrown with, as a part of the hand's.")
   (reach nil :documentation "Metres: the hand's aim takes it from that far, and it comes to the hand.  NIL: only near.")
   (haptic 0.3 :documentation "The buzz when taken (amplitude 0..1), or NIL.")
   (hand nil :transient t :documentation ":LEFT or :RIGHT while held.")
   (offset-position nil :transient t :accessor %grab-offset-position)
   (offset-rotation nil :transient t :accessor %grab-offset-rotation)
   (was-kinematic nil :transient t :accessor %grab-was-kinematic)
   (track '() :transient t :accessor %grab-track :documentation "((time position rotation) ...), latest first."))
  (:documentation "An object the player can pick up: a collider on it (or under it) is what the hand finds."))

(defvar *xr-held* (vector nil nil) "The grabbable each hand holds, or NIL.")

(defun xr-held (hand)
  "The XR-GRABBABLE HAND holds, or NIL."
  (let ((g (aref *xr-held* (%hand-index hand))))
    (and g (not (%component-destroyed g)) (game-object-of g) (not (destroyed-p (game-object-of g))) g)))

(defun %place-held (g rig)
  (multiple-value-bind (hp hq) (%hand-pose (xr-grabbable-hand g) rig)
    (let ((go (game-object-of g)))
      (setf (world-position go) (v+ hp (quat-rotate hq (%grab-offset-position g)))
            (world-rotation go) (quat-normalize (quat* hq (%grab-offset-rotation g))))
      (let ((track (cons (list (time-since-start) (world-position go) (world-rotation go)) (%grab-track g))))
        (setf (%grab-track g) (if (> (length track) 12) (subseq track 0 12) track))))))

(defun xr-grab (hand g &key (snap (xr-grabbable-snap g)))
  "HAND takes hold of grabbable G (from the other hand if that has it): at the grip with SNAP, else as it is."
  (let* ((i (%hand-index hand)) (hand (if (= i 0) :left :right)) (rig (%xr-rig (scene-of (game-object-of g))))
         (go (game-object-of g)))
    (when (xr-held hand) (xr-release hand :throw nil))
    (when (xr-grabbable-hand g) (xr-release (xr-grabbable-hand g) :throw nil))
    (multiple-value-bind (hp hq) (%hand-pose hand rig)
      (let ((inv (quat-conjugate (quat-normalize hq))))
        (setf (%grab-offset-position g) (if snap (vec3) (quat-rotate inv (v- (world-position go) hp)))
              (%grab-offset-rotation g) (if snap (quat-identity) (quat-normalize (quat* inv (world-rotation go)))))))
    (let ((rb (get-component go 'rigidbody)))
      (when rb
        (setf (%grab-was-kinematic g) (rigidbody-is-kinematic rb)
              (rigidbody-is-kinematic rb) t
              (%rb-prev-position rb) nil (%rb-prev-rotation rb) nil)))
    (setf (xr-grabbable-hand g) hand (aref *xr-held* i) g (%grab-track g) '())
    (%place-held g rig)
    (when (xr-grabbable-haptic g) (xr-haptic hand (xr-grabbable-haptic g) 0.04))
    (%send-up go 'on-grab hand)
    g))

(defun %track-velocity (track)
  "From the held pose's last ~0.1 s: velocity and angular velocity, or NIL."
  (let* ((now (first track))
         (old (or (find-if (lambda (e) (>= (- (first now) (first e)) 0.08)) (rest track)) (car (last track))))
         (dt (and old (- (first now) (first old)))))
    (when (and dt (> dt 1e-4))
      (values (v/ (v- (second now) (second old)) dt)
              (multiple-value-bind (axis angle) (quat-to-axis-angle (quat* (third now) (quat-conjugate (third old))))
                (v* axis (/ (if (> angle +pi+) (- angle +2pi+) angle) dt)))))))

(defun xr-release (hand &key (throw t))
  "HAND lets go of what it holds: with THROW (and the grabbable's), a rigidbody keeps its speed."
  (let* ((i (%hand-index hand)) (g (aref *xr-held* i)))
    (setf (aref *xr-held* i) nil)
    (when (and g (not (%component-destroyed g)) (game-object-of g) (not (destroyed-p (game-object-of g))))
      (let* ((go (game-object-of g)) (rb (get-component go 'rigidbody)) (by (xr-grabbable-hand g)))
        (setf (xr-grabbable-hand g) nil)
        (when rb
          (setf (rigidbody-is-kinematic rb) (%grab-was-kinematic g))
          (unless (rigidbody-is-kinematic rb)
            (multiple-value-bind (v w) (and throw (xr-grabbable-throw g) (%track-velocity (%grab-track g)))
              (setf (rigidbody-velocity rb) (if v (v* v (xr-grabbable-throw-scale g)) (vec3))
                    (rigidbody-angular-velocity rb) (or w (vec3))))))
        (setf (%grab-track g) '())
        (%send-up go 'on-release (or by hand))
        g))))

(defun %grabbable-of (collider rig)
  (let ((go (game-object-of collider)))
    (unless (and rig (%own-p go (game-object-of rig)))
      (let ((g (get-component-in-parent go 'xr-grabbable)))
        (and g (%live-p g) g)))))

(defun %grab-candidate (hand button rig)
  "The grabbable HAND's BUTTON would take now: the nearest at the grip, else the first its aim reaches."
  (let ((hp (%hand-pose hand rig)) (best nil) (best-d 0.0))
    (dolist (c (overlap-sphere hp *xr-grab-radius* :query-triggers t))
      (let ((g (%grabbable-of c rig)))
        (when (and g (eq (xr-grabbable-grab-button g) button))
          (let ((d (vlength (v- (world-position g) hp))))
            (when (or (null best) (< d best-d)) (setf best g best-d d))))))
    (or best
        (let ((ray (xr-aim-ray hand rig)))
          (dolist (h (raycast-all (ray-origin ray) (ray-direction ray) :max-distance 30.0) nil)
            (let ((go (raycast-hit-game-object h)))
              (unless (or (%own-p go (game-object-of rig))
                          (some (lambda (held) (and held (%under-p go (game-object-of held)))) *xr-held*))
                (let ((g (%grabbable-of (raycast-hit-collider h) rig)))
                  (return (and g (eq (xr-grabbable-grab-button g) button) (xr-grabbable-reach g)
                               (<= (raycast-hit-distance h) (xr-grabbable-reach g))
                               (values g t)))))))))))

(defun %update-grabs (scene)
  (let ((rig (%xr-rig scene)))
    (dolist (hand '(:left :right))
      (let ((held (xr-held hand)))
        (cond ((or (null rig) (not (xr-tracked-p hand)))
               (when held (xr-release hand :throw nil))
               (setf (aref *xr-held* (%hand-index hand)) nil))
              (held
               (when (or (not (%live-p held)) (not (xr-button-held hand (xr-grabbable-grab-button held))))
                 (xr-release hand)))
              (t
               (setf (aref *xr-held* (%hand-index hand)) nil)
               (dolist (button '(:grip :trigger))
                 (when (xr-button-down hand button)
                   (multiple-value-bind (g far) (%grab-candidate hand button rig)
                     (when g (xr-grab hand g :snap (or far (xr-grabbable-snap g)))
                       (return)))))))))))

(defun %hold-grabs (scene)
  "After LATE-UPDATE: what is held put at its hand again."
  (let ((rig (%xr-rig scene)))
    (when rig
      (dolist (hand '(:left :right))
        (let ((g (xr-held hand)))
          (when (and g (eq (scene-of (game-object-of g)) scene)) (%place-held g rig)))))))

;;; ---- pointing ----------------------------------------------------------------------------------------------------

(defcomponent xr-pointer ()
  ((hand :right)
   (button :trigger :documentation "The button that presses what it points at.")
   (max-distance 20.0)
   (layer-mask +everything+)
   (beam t :documentation "Draw the beam, and a dot where it rests.")
   (color '(0.55 0.8 1.0))
   (hit nil :transient t :documentation "The RAYCAST-HIT the beam rests on this frame, or NIL.")
   (target nil :transient t :documentation "The game object it rests on, or NIL.")
   (pressed nil :transient t :accessor %pointer-pressed)
   (beam-object nil :transient t :accessor %pointer-beam-object)
   (dot-object nil :transient t :accessor %pointer-dot-object))
  (:documentation "A beam from a controller's aim; what it rests on hears ON-POINTER-* (put it on the rig's object)."))

(defun %pointer-visuals (p)
  (unless (and (%pointer-beam-object p) (not (destroyed-p (%pointer-beam-object p))))
    (let ((m (make-material :shader :unlit :color (xr-pointer-color p))))
      (setf (%pointer-beam-object p) (create-primitive :cube :collider nil :material m :active nil
                                                             :parent (game-object-of p))
            (%pointer-dot-object p) (create-primitive :sphere :collider nil :material m :active nil
                                                              :parent (game-object-of p)))
      (setf (name (%pointer-beam-object p)) "Pointer beam" (name (%pointer-dot-object p)) "Pointer dot")))
  (values (%pointer-beam-object p) (%pointer-dot-object p)))

(defun %pointer-show (p ray len hit)
  (multiple-value-bind (beam dot) (%pointer-visuals p)
    (cond ((null ray) (set-active beam nil) (set-active dot nil))
          (t (let ((o (ray-origin ray)) (d (ray-direction ray)) (w 0.004))
               (set-active beam t)
               (setf (world-position beam) (v+ o (v* d (* 0.5 len)))
                     (world-rotation beam) (quat-look-rotation d))
               (setf (local-scale beam) (vec3 1 1 1))
               (let ((s (lossy-scale beam)))     ; the parent's scale undone
                 (setf (local-scale beam) (vec3 (/ w (max 1e-6 (vx s))) (/ w (max 1e-6 (vy s))) (/ len (max 1e-6 (vz s))))))
               (set-active dot (and hit t))
               (when hit
                 (setf (world-position dot) (raycast-hit-point hit) (local-scale dot) (vec3 1 1 1))
                 (let ((s (lossy-scale dot)))
                   (setf (local-scale dot) (vec3 (/ 0.02 (max 1e-6 (vx s))) (/ 0.02 (max 1e-6 (vy s)))
                                                 (/ 0.02 (max 1e-6 (vz s))))))))))))

(defun %pointer-cast (p rig)
  (let* ((hand (xr-pointer-hand p)) (ray (xr-aim-ray hand rig)) (root (game-object-of rig)))
    (dolist (h (raycast-all (ray-origin ray) (ray-direction ray) :max-distance (xr-pointer-max-distance p)
                                                                 :layer-mask (xr-pointer-layer-mask p))
               (values nil ray))
      (let ((go (raycast-hit-game-object h)))
        (unless (or (%own-p go root) (%under-p go (game-object-of p))
                    (some (lambda (held) (and held (%under-p go (game-object-of held)))) *xr-held*))
          (return (values h ray)))))))

(defun %update-pointer (p rig)
  (let* ((hand (xr-pointer-hand p))
         (on (and rig (xr-tracked-p hand) (not (xr-held hand)))))
    (multiple-value-bind (hit ray) (if on (%pointer-cast p rig) (values nil nil))
      (let ((old (xr-pointer-target p)) (new (and hit (raycast-hit-game-object hit))))
        (when (and old (destroyed-p old)) (setf old nil (xr-pointer-target p) nil))
        (setf (xr-pointer-hit p) hit)
        (unless (eq old new)
          (when old (%send-up old 'on-pointer-exit hand))
          (setf (xr-pointer-target p) new)
          (when new (%send-up new 'on-pointer-enter hand)))
        (let ((button (xr-pointer-button p)))
          (when (and new (xr-button-down hand button) (not (xr-held hand)))
            (setf (%pointer-pressed p) new)
            (%send-up new 'on-pointer-down hand))
          (when (and (%pointer-pressed p) (or (not on) (not (xr-button-held hand button))))
            (let ((pressed (%pointer-pressed p)))
              (setf (%pointer-pressed p) nil)
              (unless (destroyed-p pressed)
                (%send-up pressed 'on-pointer-up hand)
                (when (and on (eq pressed new)) (%send-up new 'on-pointer-click hand hit))))))
        (when (xr-pointer-beam p)
          (%pointer-show p (and on ray) (if hit (raycast-hit-distance hit) (xr-pointer-max-distance p)) hit))))))

(defun %update-pointers (scene)
  (let ((rig (%xr-rig scene)) (active (xr-focused-p)))
    (dolist (p (%all-of-type 'xr-pointer scene))
      (when (%live-p p) (%update-pointer p (and active rig))))))

(defmethod on-disable ((p xr-pointer))
  (setf (xr-pointer-hit p) nil (xr-pointer-target p) nil (%pointer-pressed p) nil)
  (dolist (o (list (%pointer-beam-object p) (%pointer-dot-object p)))
    (when (and o (not (destroyed-p o))) (set-active o nil))))

;;; ---- getting about -----------------------------------------------------------------------------------------------

(defcomponent xr-locomotion ()
  ((move :smooth :documentation ":SMOOTH (the stick walks where the head faces), :TELEPORT (push it to aim, let go
    to land there) or NIL.")
   (move-hand :left)
   (speed 2.0 :documentation "Metres a second, walking.")
   (turn :snap :documentation ":SNAP (a flick turns SNAP-ANGLE), :SMOOTH (TURN-SPEED) or NIL.")
   (turn-hand :right)
   (snap-angle (rad 30))
   (turn-speed (rad 90) :documentation "Radians a second, turning smoothly.")
   (teleport-speed 8.0 :documentation "How fast the arc leaves the hand: how far it reaches.")
   (max-slope (rad 40) :documentation "The steepest ground a teleport lands on.")
   (layer-mask +everything+)
   (teleport-target nil :transient t :documentation "Where a teleport would land now, or NIL.")
   (aiming nil :transient t :accessor %loco-aiming)
   (snapped nil :transient t :accessor %loco-snapped)
   (fall 0.0 :transient t :accessor %loco-fall)
   (arc '() :transient t :accessor %loco-arc)
   (marker nil :transient t :accessor %loco-marker))
  (:documentation "Getting about in a headset: on the rig's object, or on what carries it (a CHARACTER-CONTROLLER
   there walks it)."))

(defun xr-turn (rig-object angle &optional (rig (%loco-rig-of rig-object)))
  "Turn RIG-OBJECT by ANGLE (radians, + to the left) about the head, so the player stays where they stand."
  (let* ((pivot (if (and rig (xr-rig-head rig)) (world-position (xr-rig-head rig)) (world-position rig-object)))
         (q (quat-axis-angle (vec3 0 1 0) angle))
         (p (world-position rig-object)))
    (setf (world-rotation rig-object) (quat-normalize (quat* q (world-rotation rig-object)))
          (world-position rig-object) (v+ pivot (quat-rotate q (v- p pivot))))
    rig-object))

(defun %loco-rig-of (x) (or (get-component x 'xr-rig) (get-component-in-children x 'xr-rig)))

(defun xr-teleport (rig-object point &optional (rig (%loco-rig-of rig-object)))
  "Move RIG-OBJECT so the player stands at POINT (on the floor): the head over it, the floor at its height."
  (let* ((head (and rig (xr-rig-head rig)))
         (off (if head (v- (world-position head) (world-position rig-object)) (vec3)))
         (floor-y (if rig (- (vy (world-position rig-object)) (vy (world-position (game-object-of rig)))) 0.0)))
    ;; ROOT carries the rig; its floor is the rig's, FLOOR-Y above or below the root
    (setf (world-position rig-object) (vec3 (- (vx point) (vx off)) (+ (vy point) floor-y) (- (vz point) (vz off))))
    rig-object))

(defun %teleport-arc (l rig)
  "The arc from the move hand's aim: its points, and where it lands on ground flat enough (a RAYCAST-HIT) or NIL."
  (let* ((ray (xr-aim-ray (xr-locomotion-move-hand l) rig)) (root (game-object-of l))
         (p (ray-origin ray)) (v (v* (ray-direction ray) (xr-locomotion-teleport-speed l)))
         (g (vec3 0 -9.81 0)) (step 0.05) (points (list p)) (cos-max (cos (xr-locomotion-max-slope l))))
    (dotimes (i 60 (values (nreverse points) nil))
      (let* ((q (v+ (v+ p (v* v step)) (v* g (* 0.5 step step)))) (seg (v- q p)) (len (vlength seg)))
        (when (> len 1e-6)
          (let ((hit (dolist (h (raycast-all p seg :max-distance len :layer-mask (xr-locomotion-layer-mask l)) nil)
                       (unless (or (%own-p (raycast-hit-game-object h) root)
                                   (%own-p (raycast-hit-game-object h) (game-object-of rig)))
                         (return h)))))
            (when hit
              (push (raycast-hit-point hit) points)
              (return (values (nreverse points) (and (>= (vy (raycast-hit-normal hit)) cos-max) hit))))))
        (push q points)
        (setf p q v (v+ v (v* g step)))))))

(defun %loco-visuals (l n)
  (let ((root (game-object-of l)))
    (unless (and (%loco-marker l) (not (destroyed-p (%loco-marker l))))
      (setf (%loco-marker l) (create-primitive :cylinder :collider nil :active nil :parent root
                                                         :material (make-material :shader :unlit :color '(0.4 1.0 0.6))))
      (setf (name (%loco-marker l)) "Teleport marker"))
    (loop while (< (length (%loco-arc l)) n)
          do (let ((d (create-primitive :cube :collider nil :active nil :parent root
                                              :material (make-material :shader :unlit :color '(0.6 0.9 1.0)))))
               (setf (name d) "Teleport arc")
               (setf (%loco-arc l) (append (%loco-arc l) (list d)))))
    (values (%loco-marker l) (%loco-arc l))))

(defun %world-scaled (obj size)
  "OBJ's local scale set so it is SIZE (a vec3) in the world, whatever its parent's scale."
  (setf (local-scale obj) (vec3 1 1 1))
  (let ((s (lossy-scale obj)))
    (setf (local-scale obj) (vec3 (/ (vx size) (max 1e-6 (vx s))) (/ (vy size) (max 1e-6 (vy s)))
                                  (/ (vz size) (max 1e-6 (vz s)))))))

(defun %show-teleport (l points hit)
  (multiple-value-bind (marker dots) (%loco-visuals l 16)
    (let ((k (length points)))
      (loop for d in dots for i from 0
            do (let ((j (floor (* i (max 0 (1- k))) 16))) ; points spread along the arc
                 (cond ((and points (< (1+ j) k))
                        (set-active d t)
                        (setf (world-position d) (nth j points))
                        (%world-scaled d (vec3 0.025 0.025 0.025)))
                       (t (set-active d nil))))))
    (set-active marker (and hit t))
    (when hit
      (setf (world-position marker) (raycast-hit-point hit) (world-rotation marker) (quat-identity))
      (%world-scaled marker (vec3 0.6 0.01 0.6)))))

(defun %hide-teleport (l)
  (when (%loco-marker l) (unless (destroyed-p (%loco-marker l)) (set-active (%loco-marker l) nil)))
  (dolist (d (%loco-arc l)) (unless (destroyed-p d) (set-active d nil))))

(defmethod update ((l xr-locomotion))
  (let ((rig (%loco-rig-of l)) (root (game-object-of l)) (dt (delta-time)))
    ;; unfocused (the system's menu up), the sticks are the menu's: an aimed teleport is let go of, not taken
    (unless (and rig (xr-focused-p))
      (setf (%loco-aiming l) nil (xr-locomotion-teleport-target l) nil)
      (%hide-teleport l)
      (return-from update nil))
    ;; TURNING
    (let ((x (vx (xr-stick (xr-locomotion-turn-hand l)))))
      (ecase (xr-locomotion-turn l)
        ((nil))
        (:snap (cond ((< (abs x) 0.4) (setf (%loco-snapped l) nil))
                     ((and (> (abs x) 0.7) (not (%loco-snapped l)))
                      (setf (%loco-snapped l) t)
                      (xr-turn root (* (- (signum x)) (xr-locomotion-snap-angle l)) rig))))
        (:smooth (when (> (abs x) 0.15)
                   (xr-turn root (* (- x) (xr-locomotion-turn-speed l) dt) rig)))))
    ;; MOVING
    (let ((stick (xr-stick (xr-locomotion-move-hand l))) (cc (get-component l 'character-controller)))
      (ecase (xr-locomotion-move l)
        ((nil))
        (:smooth
         (let* ((look (forward (xr-rig-head rig))) (flat (vec3 (vx look) 0 (vz look)))
                (ahead (if (> (vlength-sq flat) 1e-8) (vnormalize flat) (vec3 0 0 -1)))
                (side (vcross ahead (vec3 0 1 0)))
                (in (vclamp-length stick 1.0))
                (move (v* (v+ (v* side (vx in)) (v* ahead (vy in))) (xr-locomotion-speed l))))
           (cond (cc (if (is-grounded cc)
                         (setf (%loco-fall l) -1.0)
                         (decf (%loco-fall l) (* 9.81 dt)))
                     (setf (vy move) (%loco-fall l))
                     (move cc (v* move dt)))
                 (t (setf (world-position root) (v+ (world-position root) (v* move dt)))))))
        (:teleport
         (cond ((> (vy stick) 0.6)
                (setf (%loco-aiming l) t)
                (multiple-value-bind (points hit) (%teleport-arc l rig)
                  (setf (xr-locomotion-teleport-target l) (and hit (raycast-hit-point hit)))
                  (%show-teleport l points hit)))
               ((and (%loco-aiming l) (< (vlength stick) 0.3))
                (setf (%loco-aiming l) nil)
                (%hide-teleport l)
                (let ((to (xr-locomotion-teleport-target l)))
                  (setf (xr-locomotion-teleport-target l) nil)
                  (when to (xr-teleport root to rig) (setf (%loco-fall l) 0.0))))))))))

(defmethod on-disable ((l xr-locomotion))
  (setf (%loco-aiming l) nil (xr-locomotion-teleport-target l) nil)
  (%hide-teleport l))

;;; ---- the frame ---------------------------------------------------------------------------------------------------

(defun %xr-interact (scene)
  ;; unfocused, the buttons are the menu's: what is held stays held, a press is let go of without a click
  (cond ((xr-focused-p) (%update-grabs scene))
        ((xr-active-p))
        (t
         (dolist (hand '(:left :right)) (when (aref *xr-held* (%hand-index hand)) (xr-release hand :throw nil)))))
  (%update-pointers scene))

(pushnew '%xr-interact *xr-rig-hooks*)
(pushnew '%hold-grabs *late-frame-hooks*)
