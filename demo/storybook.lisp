;;;; storybook.lisp -- every part of stage on show, a station each, round a hub: in a window, on glass, in a headset.
;;;;
;;;;   (stage-demo:make-storybook)                     the scene (current), on any platform
;;;;   (stage-demo:main :scene :storybook)             kiln's: the window (or the headset), then the loop
;;;;
;;;; The hub's board lists the stations; each has a sign saying what it shows and how, and buttons that do things.
;;;;
;;;;   window      W A S D walk, the mouse looks (click to hold the pointer, Esc lets go); 1-9, 0, Y-P and V go to a
;;;;               station, Tab the next, H the hub; E presses the button in the middle of the view (or click one
;;;;               while the pointer is free); F shows the frame's numbers
;;;;   glass       the left thumb walks, the right looks; tap a button to press it; tap the top corners to go to the
;;;;               last or next station
;;;;   headset     either trigger points and presses; the grip takes things; the left stick, pushed, aims a teleport;
;;;;               the right stick turns; the numbers are on the left wrist
;;;;
;;;; A station is a function that builds it about *HERE*: STATION-POINT turns its own coordinates (x across, y up, -z
;;;; away from the hub) into the world's.  Things with rigidbodies are made in the world's space (not parented), so the
;;;; physics sees them as they are.

(in-package #:stage-demo)

(export '(make-storybook storybook-station-names go-to-station visitor button))

(defvar *stations* '() "(title blurb builder), in order round the ring.")
(defvar *station-objects* '() "The stations' origins (game objects), in order, once built.")
(defvar *here* nil "The station being built: its origin object.")
(defvar *click* nil "A button's click.")
(defvar *whoosh* nil "Going to a station.")
(defparameter *ring-radius* 22.0)

(defmacro defstation (name title blurb &body body)
  "A station: TITLE on its sign over BLURB; BODY builds it, with *HERE* its origin."
  `(progn (defun ,name ()
            ;; the station's own STATION-POINT and STATION-ROTATION: what its routines call later sees this station
            (let ((%here *here*))
              (flet ((station-point (x y z) (transform-point %here (vec3 x y z)))
                     (station-rotation (&optional (yaw 0.0))
                       (quat* (world-rotation %here) (quat-axis-angle (vec3 0 1 0) yaw))))
                (declare (ignorable #'station-point #'station-rotation))
                ,@body)))
          (setf *stations* (append (remove ',name *stations* :key #'third)
                                   (list (list ,title ,(substitute #\Space #\Newline blurb) ',name))))
          ',name))

(defun storybook-station-names () (mapcar #'first *stations*))

(defun station-point (x y z)
  "The world's point at X Y Z in the station's own space."
  (transform-point *here* (vec3 x y z)))

(defun station-rotation (&optional (yaw 0.0))
  (quat* (world-rotation *here*) (quat-axis-angle (vec3 0 1 0) yaw)))

(defun deco (kind x y z &key (scale 1) (material (default-material)) euler (collider t) name)
  "A primitive, parented to the station at X Y Z (its own space): scenery."
  (let ((g (create-primitive kind :parent *here* :position (vec3 x y z) :scale scale :material material :euler euler
                                  :collider collider)))
    (when name (setf (name g) name))
    g))

(defun solid (kind x y z &key (scale 1) material (mass 1.0) (bounciness nil) name grab)
  "A primitive with a rigidbody at the station's X Y Z, in the world's space."
  (let ((g (create-primitive kind :position (station-point x y z) :rotation (station-rotation) :scale scale
                                  :material (or material (default-material)))))
    (when name (setf (name g) name))
    (add-component g 'rigidbody :mass mass)
    (when bounciness (setf (collider-bounciness (get-component g 'collider)) bounciness))
    (when grab (add-component g 'xr-grabbable :reach 3.0))
    g))

(defun label (text x y z &key (size 0.06) (width 1.0) height (align :center) (background '(0.08 0.09 0.12 0.8))
                              (color '(1 1 1)) (parent *here*) (yaw 0.0))
  "A text panel in the station at X Y Z, facing the hub (or turned by YAW)."
  (let ((g (make-game-object "Label" :parent parent :position (vec3 x y z)
                                     :rotation (quat-axis-angle (vec3 0 1 0) yaw))))
    (add-component g 'text-panel :text text :size size :width width :height height :align align :background background :color color)
    g))

(defun mat (color &rest keys) (apply #'make-material :color color keys))

;;; ---- buttons: pressed by a headset's pointer, a click, a tap, or E ----------------------------------------------

(defcomponent button ()
  ((action nil :documentation "A function of no arguments.")
   (color '(0.25 0.45 0.8))
   (here nil :documentation "Its station's origin: *HERE* while ACTION runs.")
   (lit nil :transient t)
   (body nil :transient t))
  (:documentation "A box with a label; pressing it calls ACTION."))

(defun make-button (text x y z action &key (width 0.5) (color '(0.25 0.45 0.8)) (parent *here*))
  (let* ((root (make-game-object (format nil "Button ~A" text) :parent parent :position (vec3 x y z)))
         (body (create-primitive :cube :parent root :scale (vec3 width 0.18 0.06)
                                       :material (make-material :color color :specular 0.3))))
    (setf (name body) "Body")
    (let ((l (make-game-object "Label" :parent root :position (vec3 0 0.0 0.035))))
      (add-component l 'text-panel :text text :size 0.07 :width width :height 0.16 :padding 0.02 :align :center
                                   :background nil))
    (add-component root 'button :action action :color color :here *here*)
    (setf (button-body (get-component root 'button)) body)
    root))

(defun %button-tint (b c)
  (let ((m (mesh-renderer-material (get-component (button-body b) 'mesh-renderer))))
    (setf (material-color m) (stage::%color4 c))
    (material-changed m)))

(defun press (b)
  "Press the button B: its action, a click, a flash."
  (when (button-action b) (let ((*here* (button-here b))) (funcall (button-action b))))
  (play-clip-at-point *click* (world-position b) :volume 0.5)
  (%button-tint b '(1 1 1))
  (start-routine b (seq (wait 0.12) (call (lambda () (%button-tint b (if (button-lit b) '(0.5 0.7 1.0)
                                                                          (button-color b))))))))

(defmethod on-pointer-enter ((b button) hand)
  (declare (ignore hand))
  (setf (button-lit b) t)
  (%button-tint b '(0.5 0.7 1.0)))

(defmethod on-pointer-exit ((b button) hand)
  (declare (ignore hand))
  (setf (button-lit b) nil)
  (%button-tint b (button-color b)))

(defmethod on-pointer-click ((b button) hand hit)
  (declare (ignore hit))
  (when (member hand '(:left :right)) (xr-haptic hand 0.4 0.04))
  (press b))

(defun %button-under (ray)
  "The button RAY hits first (through glass: labels and triggers have no colliders), or NIL."
  (let ((hit (raycast (ray-origin ray) (ray-direction ray) :max-distance 30)))
    (and hit (loop for o = (raycast-hit-game-object hit) then (let ((p (transform-parent o))) (and p (game-object-of p)))
                   while o
                   do (let ((b (get-component o 'button))) (when b (return b)))))))


;;; ---- the visitor: walks in the window and on glass; in a headset its rig's locomotion moves it ----------------

(defcomponent visitor ()
  ((speed 5.0) (look-speed 0.0025) (pad-look 2.4)
   (touch nil)
   (station -1 :transient t :documentation "The station last gone to (-1, the hub).")
   (yaw 0.0 :transient t) (pitch 0.0 :transient t) (fall 0.0 :transient t)))

(defun visitor-eye (v) (find-child v "Eye"))

(defmethod start ((v visitor))
  (setf (visitor-yaw v) (nth-value 1 (quat-to-euler (world-rotation v)))))

(defun go-to-station (i &optional (v (get-component (find-object "Visitor") 'visitor)))
  "Stand the visitor before station I (0-based; -1 the hub), facing it."
  (let* ((n (length *station-objects*)) (i (if (minusp i) -1 (mod i n))))
    (setf (visitor-station v) i)
    (multiple-value-bind (at facing)
        (if (minusp i)
            (values (vec3 0 1.0 5.5) (vec3 0 1.0 0))
            (let ((o (nth i *station-objects*)))
              (values (v+ (transform-point o (vec3 0 0 2.4)) (vec3 0 1.0 0))
                      (v+ (world-position o) (vec3 0 1.0 0)))))
      (let ((d (v- facing at)))
        (setf (visitor-yaw v) (atan (- (vx d)) (- (vz d))) (visitor-pitch v) 0.0 (visitor-fall v) 0.0))
      (setf (world-position v) at
            (local-rotation v) (quat-axis-angle (vec3 0 1 0) (visitor-yaw v)))
      (when (xr-active-p)
        (xr-teleport (game-object-of v) (v- at (vec3 0 1.0 0)))))
    (play-clip-at-point *whoosh* (world-position v) :volume 0.3)
    i))


(defparameter *station-keys* '(:1 :2 :3 :4 :5 :6 :7 :8 :9 :0 :y :u :i :o :p :v))

(defun %station-hops (v)
  (loop for k in *station-keys* for i from 0
        when (key-down k) do (go-to-station i v))
  (when (key-down :tab) (go-to-station (if (or (key-held :left-shift) (key-held :right-shift))
                                           (1- (visitor-station v)) (1+ (visitor-station v)))
                                       v))
  (when (key-down :h) (go-to-station -1 v))
  (when (gamepad-button-down :right-shoulder) (go-to-station (1+ (visitor-station v)) v))
  (when (gamepad-button-down :left-shoulder) (go-to-station (1- (visitor-station v)) v)))

(defun %touch-walk (v)
  "(values walk look) from the thumbs; taps press buttons or, in the top corners, hop stations."
  (let* ((w (max 1 (screen-width))) (h (max 1 (screen-height))) (half (/ w 2)) (walk (vec2 0 0)) (look (vec2 0 0)))
    (dolist (tc (touches))
      (let* ((s (touch-start-position tc)) (left (< (vx s) half))
             (drag (v- (touch-position tc) s))
             (tap (and (eq (touch-phase tc) :ended) (< (vlength drag) 12))))
        (cond (tap (cond ((and (< (vy s) (* 0.12 h)) (< (vx s) (* 0.15 w))) (go-to-station (1- (visitor-station v)) v))
                         ((and (< (vy s) (* 0.12 h)) (> (vx s) (* 0.85 w))) (go-to-station (1+ (visitor-station v)) v))
                         (t (let* ((cam (get-component (visitor-eye v) 'camera))
                                   (b (%button-under (screen-point-to-ray cam (vx s) (vy s) w h))))
                              (when b (press b))))))
              (left (setf walk (vclamp-length (vec2 (/ (vx drag) 80.0) (/ (vy drag) -80.0)) 1.0)))
              (t (setf look (v+ look (touch-delta tc)))))))
    (values walk look)))

(defmethod update ((v visitor))
  (unless (xr-active-p)
    (multiple-value-bind (walk look) (if (visitor-touch v) (%touch-walk v) (values (vec2 0 0) (vec2 0 0)))
      (let ((dt (delta-time)) (cc (get-component v 'character-controller)) (eye (visitor-eye v)))
        (decf (visitor-yaw v) (* 2 (visitor-look-speed v) (vx look)))
        (decf (visitor-pitch v) (* 2 (visitor-look-speed v) (vy look)))
        (when (cursor-locked)
          (let ((d (mouse-delta)))
            (decf (visitor-yaw v) (* (visitor-look-speed v) (vx d)))
            (decf (visitor-pitch v) (* (visitor-look-speed v) (vy d)))))
        (decf (visitor-yaw v) (* dt (visitor-pad-look v) (gamepad-axis :right-x)))
        (incf (visitor-pitch v) (* dt (visitor-pad-look v) (gamepad-axis :right-y)))
        (setf (visitor-pitch v) (clampf (visitor-pitch v) -1.45 1.45))
        (setf (local-rotation v) (quat-axis-angle (vec3 0 1 0) (visitor-yaw v))
              (local-rotation eye) (quat-axis-angle (vec3 1 0 0) (visitor-pitch v)))
        (let* ((in (vclamp-length (vec3 (+ (axis :horizontal) (vx walk)) 0 (- (+ (axis :vertical) (vy walk)))) 1.0))
               (move (v* (quat-rotate (local-rotation v) in) (visitor-speed v))))
          (if (is-grounded cc)
              (setf (visitor-fall v) (if (button-down :jump) 5.0 -1.0))
              (decf (visitor-fall v) (* 9.81 dt)))
          (setf (vy move) (visitor-fall v))
          (move cc (v* move dt)))
        (%station-hops v)
        ;; the pointer: free, a click on a button presses it, else holds the pointer; held, E presses what is ahead
        (let ((cam (get-component eye 'camera)))
          (cond ((key-down :escape) (setf (cursor-locked) nil))
                ((and (mouse-button-down :left) (not (cursor-locked)) (not (visitor-touch v)))
                 (let ((b (%button-under (screen-point-to-ray cam (vx (mouse-position)) (vy (mouse-position))
                                                              (max 1 (screen-width)) (max 1 (screen-height))))))
                   (if b (press b) (setf (cursor-locked) t))))
                ((or (key-down :e) (gamepad-button-down :a) (and (cursor-locked) (mouse-button-down :left)))
                 (let ((b (%button-under (make-ray (world-position eye) (forward eye))))) (when b (press b))))))
        (when (key-down :f) (toggle-stats))))))

;;; ---- the frame's numbers: before the eye in a window, on the left wrist in a headset -----------------------------

(defcomponent stats-panel ()
  ((every 0.25) (left 0.0 :transient t) (frames 0 :transient t) (seconds 0.0 :transient t))
  (:documentation "fps, what was drawn and culled, the visitor's station: a TEXT-PANEL beside it, a few times a second."))

(defmethod update ((s stats-panel))
  (incf (stats-panel-frames s))
  (incf (stats-panel-seconds s) (delta-time))
  (when (<= (decf (stats-panel-left s) (delta-time)) 0)
    (setf (stats-panel-left s) (stats-panel-every s))
    (let* ((fps (if (plusp (stats-panel-seconds s)) (/ (stats-panel-frames s) (stats-panel-seconds s)) 0))
           (st (render-stats)) (v (find-object "Visitor"))
           (i (if v (visitor-station (get-component v 'visitor)) -1)))
      (setf (stats-panel-frames s) 0 (stats-panel-seconds s) 0.0)
      (setf (text-panel-text (get-component s 'text-panel))
            (format nil "~,1F fps~%~D drawn, ~D culled~%~A" fps (getf st :drawn 0) (getf st :culled 0)
                    (if (minusp i) "the hub" (first (nth i *stations*))))))))

(defun toggle-stats ()
  (dolist (n '("Stats" "Wrist stats"))
    (let ((o (find-object n))) (when o (set-active o (not (active-self o)))))))

;;; ---- the hub -----------------------------------------------------------------------------------------------------

(defun make-hub ()
  ;; no collider: a cylinder's is a capsule, which squashed this flat would be a ball over the hub
  (create-primitive :cylinder :position (vec3 0 0.05 0) :scale (vec3 6 0.1 6) :collider nil
                              :material (mat '(0.3 0.32 0.38) :specular 0.1))
  (let ((board (make-game-object "Directory" :position (vec3 0 2.75 0))))
    (add-component board 'text-panel :size 0.11 :width 3.2 :align :left
                                     :text (format nil "STAGE STORYBOOK~%~{~A~%~}~%Walk to a station, or ~
                                                         press its key; in a headset, point and pull."
                                                   (loop for s in *stations* for k in *station-keys*
                                                         collect (format nil "~A  ~A" (%key-name k) (first s)))))
    ;; the board's back says the same to the far side
    (let ((back (make-game-object "Directory back" :parent board :rotation (quat-axis-angle (vec3 0 1 0) pi))))
      (add-component back 'text-panel :size 0.11 :width 3.2 :align :left
                                      :text (text-panel-text (get-component board 'text-panel)))))
  ;; buttons for the stations, under the board, both sides
  (dolist (side (list 0.0 pi))
    (let ((row (make-game-object "Hops" :position (vec3 0 1.12 0) :rotation (quat-axis-angle (vec3 0 1 0) side))))
      (loop for s in *stations* for i from 0
            for col = (mod i 6) for line = (floor i 6)
            do (let ((i i))
                 (make-button (format nil "~A" (%key-name (nth i *station-keys*)))
                              (+ -1.4 (* 0.56 col)) (* -0.22 line) 0.08 (lambda () (go-to-station i))
                              :width 0.5 :parent row))))))

(defun %key-name (k)
  (case k (:minus "-") (:equals "=") (t (string-upcase (symbol-name k)))))

(defun build-stations ()
  (setf *station-objects* '())
  (let ((n (length *stations*)))
    (loop for (title blurb builder) in *stations* for i from 0
          do (let* ((a (* 2 pi (/ i n)))
                    (o (make-game-object (format nil "Station ~D" (1+ i))
                                         :position (vec3 (* *ring-radius* (sin a)) 0 (* *ring-radius* (cos a))))))
               ;; +Z (its signs' front) faces the hub
               (setf (world-rotation o) (quat-look-rotation (v- (world-position o) (vec3 0 0 0))))
               (push o *station-objects*)
               (let ((*here* o))
                 (deco :cylinder 0 0.03 -1.2 :scale (vec3 6.4 0.06 5.2) :material (mat '(0.4 0.42 0.46) :specular 0.05)
                       :collider nil :name "Floor")
                 (let ((sign (label blurb 0 2.4 -2.8 :size 0.13 :width 4.4 :align :left)))
                   (setf (name sign) "Sign"))
                 (label (format nil "~A   ~A" (%key-name (nth i *station-keys*)) title) 0 3.08 -2.8 :size 0.2
                        :width 4.4 :align :left :background '(0.2 0.38 0.7 0.92))
                 (funcall builder))))
    (setf *station-objects* (nreverse *station-objects*))))

;;; ---- the stations ------------------------------------------------------------------------------------------------

(defstation st-transforms "Objects and transforms"
  "Game objects in a tree: a moon goes round a planet that goes round a sun, each turning only its own transform.
Scale and rotation pass down to the children. Buttons: speed it up, flip the planet's size."
  (let* ((sun (deco :sphere 0 1.4 -1.4 :scale 0.6 :collider nil :name "Sun"
                    :material (mat '(1 0.8 0.3) :emission '(1.0 0.6 0.1))))
         (orbit (make-game-object "Orbit" :parent sun :euler (list (rad 20) 0 0)))
         (planet (create-primitive :sphere :parent orbit :position (vec3 2.2 0 0) :scale 0.4 :collider nil
                                           :material (mat '(0.3 0.5 1.0))))
         (moon-orbit (make-game-object "Moon orbit" :parent planet))
         (moon (create-primitive :sphere :parent moon-orbit :position (vec3 0.9 0 0) :scale 0.35 :collider nil
                                         :material (mat '(0.8 0.8 0.8))))
         (speed 1.0))
    (declare (ignore moon))
    (start-routine orbit (each-frame (lambda (dt) (rotate orbit (vec3 0 1 0) (* speed 0.6 dt)))))
    (start-routine moon-orbit (each-frame (lambda (dt) (rotate moon-orbit (vec3 0 1 0) (* speed 2.0 dt)))))
    (make-button "Faster" -0.6 0.9 0.2 (lambda () (setf speed (if (> speed 3) 1.0 (* speed 1.6)))))
    (make-button "Big planet" 0.6 0.9 0.2
                 (lambda () (tween-scale planet (if (> (vx (local-scale planet)) 0.5) (vec3 0.4 0.4 0.4) (vec3 0.8 0.8 0.8))
                                         0.5 :ease :out-back)))))

(defstation st-materials "Materials"
  "Lit with a highlight, matte, unlit, glowing (emission), see-through (alpha), added light (additive), a checker texture
tiled, and nearest-pixel filtering. Each is a MATERIAL on a MESH-RENDERER."
  (let ((specs (list (list "shiny" (mat '(0.85 0.2 0.2) :specular 0.9 :shininess 80))
                     (list "matte" (mat '(0.2 0.7 0.3) :specular 0.0))
                     (list "unlit" (mat '(0.3 0.5 1.0) :shader :unlit))
                     (list "emission" (mat '(0.2 0.2 0.2) :emission '(1.2 0.5 1.0)))
                     (list "alpha" (mat '(0.4 0.9 1.0 0.4) :transparent t))
                     (list "additive" (mat '(1.0 0.6 0.2 0.8) :transparent t :blend :additive))
                     (list "texture" (make-material :texture (checker-texture :size 128 :squares 4) :tiling (vec2 2 2)))
                     (list "nearest" (make-material :texture (texture-from-function
                                                              8 8 (lambda (x y) (if (evenp (+ x y)) (values 240 200 40)
                                                                                    (values 40 40 60)))
                                                              :filter :nearest :name "pixels"))))))
    (loop for (name m) in specs for i from 0
          for x = (+ -2.1 (* 0.6 i))
          do (let ((s (deco (if (evenp i) :sphere :cube) x 1.2 -1.6 :scale 0.42 :material m :collider nil)))
               (start-routine s (each-frame (lambda (dt) (rotate s (vec3 0 1 0) (* 0.5 dt))))))
             (label name x 0.8 -1.6 :size 0.05 :width 0.58))))

(defstation st-lights "Lights"
  "The sun is a directional light; here are a point light going round and a spot light sweeping. A frame takes the sun
and the three lights nearest the eye. Buttons: change the point light's colour, turn the spot on or off."
  (deco :cube 0 0.3 -1.6 :scale (vec3 3.2 0.1 2.2) :material (mat '(0.9 0.9 0.9) :specular 0.4))
  (dotimes (i 3) (deco :sphere (- (* 1.0 i) 1.0) 0.7 -1.6 :scale 0.5 :material (mat '(0.9 0.9 0.9) :specular 0.6)))
  (let* ((pivot (make-game-object "Pivot" :parent *here* :position (vec3 0 1.4 -1.6)))
         (bulb (create-primitive :sphere :parent pivot :position (vec3 1.4 0 0) :scale 0.12 :collider nil
                                         :material (mat '(1 1 1) :shader :unlit)))
         (pl (add-component bulb 'light :kind :point :color (vec3 1 0.4 0.2) :intensity 3.0 :range 4))
         (spot (make-game-object "Spot" :parent *here* :position (vec3 0 3.0 -0.6)))
         (sl (add-component spot 'light :kind :spot :intensity 4.0 :range 6 :spot-angle (rad 30)))
         (colors (list (vec3 1 0.4 0.2) (vec3 0.2 0.6 1) (vec3 0.4 1 0.3) (vec3 1 1 1))))
    (start-routine pivot (each-frame (lambda (dt) (rotate pivot (vec3 0 1 0) (* 1.2 dt)))))
    (start-routine spot (each-frame (lambda (dt) (declare (ignore dt))
                                      (look-at spot (station-point (* 1.2 (sin (* 1.3 (time-since-start)))) 0.3 -1.6)))))
    (make-button "Colour" -0.6 0.9 0.4
                 (lambda () (setf colors (append (rest colors) (list (first colors)))
                                  (light-color pl) (first colors)
                                  (material-color (mesh-renderer-material (get-component bulb 'mesh-renderer)))
                                  (vec4 (vx (first colors)) (vy (first colors)) (vz (first colors)) 1))))
    (make-button "Spot" 0.6 0.9 0.4 (lambda () (setf (enabled sl) (not (enabled sl)))))))

(defstation st-physics "Physics"
  "Rigidbodies with gravity, box and sphere colliders, friction and bounciness (the balls: 0, 0.5 and 0.9), and a
spring joint holding a weight. Buttons: build the stack again, drop the balls, kick the weight."
  (let ((crate (make-material :texture (crate-texture) :specular 0.1)) (objs '()) (weight nil))
    (labels ((clear () (dolist (o objs) (unless (destroyed-p o) (destroy o))) (setf objs '()))
             (stack ()
               (loop for row from 0 below 3
                     do (loop for k from 0 below (- 3 row)
                              do (push (solid :cube (+ -2.0 (* 0.51 k) (* 0.255 row)) (+ 0.31 (* 0.5 row)) -1.6
                                              :scale 0.5 :material crate :mass 1.0 :grab t)
                                       objs))))
             (balls ()
               (loop for b in '(0.0 0.5 0.9) for i from 0
                     do (push (solid :sphere (+ 0.0 (* 0.5 i)) 2.4 -1.2 :scale 0.3 :bounciness b :mass 0.5 :grab t
                                     :material (mat (list 0.9 (* 0.4 i) 0.2) :specular 0.6))
                              objs))))
      (stack) (balls)
      (make-button "Stack" -0.9 0.9 0.6 (lambda () (clear) (stack) (balls)))
      (make-button "Drop" 0.0 0.9 0.6 (lambda () (balls)))
      ;; THE SPRING: a weight hung from a point in the air
      (setf weight (solid :sphere 1.9 1.4 -1.6 :scale 0.35 :mass 1.0 :material (mat '(0.7 0.7 0.75) :specular 0.8)
                          :grab t :name "Weight"))
      (add-component weight 'spring-joint :connected-anchor (station-point 1.9 2.6 -1.6) :spring 30.0 :damper 0.4)
      (deco :sphere 1.9 2.6 -1.6 :scale 0.08 :collider nil :material (mat '(0.3 0.3 0.3)))
      (let ((line (make-game-object "Spring line")))
        (add-component line 'line-renderer :color (vec4 0.9 0.9 0.6 1) :width 2.0)
        (start-routine line (each-frame (lambda (dt) (declare (ignore dt))
                                          (unless (destroyed-p weight)
                                            (setf (line-renderer-points (get-component line 'line-renderer))
                                                  (list (station-point 1.9 2.6 -1.6) (world-position weight))))))))
      (make-button "Kick" 0.9 0.9 0.6
                   (lambda () (add-force (get-component weight 'rigidbody)
                                         (quat-rotate (station-rotation) (vec3 3 1 0)) :velocity-change))))))

(defcomponent zone () ((inside 0 :transient t) (lamp nil))
  (:documentation "A trigger: its lamp glows while anything is inside."))
(defmethod on-trigger-enter ((z zone) other)
  (declare (ignore other))
  (when (= 1 (incf (zone-inside z))) (%glow (zone-lamp z) t)))
(defmethod on-trigger-exit ((z zone) other)
  (declare (ignore other))
  (when (zerop (setf (zone-inside z) (max 0 (1- (zone-inside z))))) (%glow (zone-lamp z) nil)))
(defun %glow (o on)
  (let ((m (mesh-renderer-material (get-component o 'mesh-renderer))))
    (setf (material-emission m) (if on (vec3 0.2 1.2 0.4) (vec3 0 0 0)))
    (material-changed m)))

(defstation st-queries "Triggers and raycasts"
  "The green box is a trigger: it reports what enters and leaves (the lamp lights). The red beam is a RAYCAST each
frame, swept across; the dot is where it hits. Push a ball into the box, or roll one through the beam."
  (let* ((zone (make-game-object "Zone" :position (station-point -1.0 0.5 -1.6) :rotation (station-rotation)))
         (lamp (deco :sphere -1.0 1.4 -2.6 :scale 0.25 :collider nil :material (mat '(0.3 0.5 0.3)))))
    (add-component zone 'box-collider :size (vec3 1.2 1 1.2) :is-trigger t)
    (add-component zone 'zone :lamp lamp)
    (add-component zone 'line-renderer :points (%box-outline 0.6 0.5 0.6) :world-space nil :color (vec4 0.3 1 0.4 1)
                                       :width 2.0))
  (dotimes (i 2) (solid :sphere (+ -1.0 (* 0.6 i)) 0.3 -0.2 :scale 0.35 :mass 0.5 :grab t
                        :material (mat '(0.9 0.8 0.3) :specular 0.5)))
  (deco :cube 1.6 0.6 -2.3 :scale (vec3 0.3 1.2 0.3) :material (mat '(0.5 0.5 0.55)) :name "Post")
  (let* ((laser (make-game-object "Laser" :position (station-point 1.6 0.4 -2.1)))
         (dot (create-primitive :sphere :scale 0.07 :collider nil :material (mat '(1 0.2 0.2) :shader :unlit)))
         (lr (add-component laser 'line-renderer :color (vec4 1 0.2 0.2 1) :width 3.0)))
    (start-routine laser
                   (each-frame (lambda (dt) (declare (ignore dt))
                                 (let* ((a (* 0.6 (sin (* 0.8 (time-since-start)))))
                                        (dir (quat-rotate (station-rotation (+ a 0.9)) (vec3 0 0 1)))
                                        (from (world-position laser))
                                        (hit (raycast from dir :max-distance 6)))
                                   (setf (world-position dot) (if hit (raycast-hit-point hit) (v+ from (v* dir 6)))
                                         (line-renderer-points lr) (list from (world-position dot)))))))))

(defun %box-outline (x y z)
  "A box's twelve edges as a line renderer's segment list, half-sizes X Y Z."
  (let ((c (loop for i below 8 collect (vec3 (if (logbitp 0 i) x (- x)) (if (logbitp 1 i) y (- y)) (if (logbitp 2 i) z (- z))))))
    (loop for (a b) in '((0 1) (2 3) (4 5) (6 7) (0 2) (1 3) (4 6) (5 7) (0 4) (1 5) (2 6) (3 7))
          append (list (nth a c) (nth b c)))))

(defstation st-character "The character controller"
  "What you walk with: a capsule that slides along walls, climbs steps up to its step offset and slopes up to its
slope limit, and is grounded or not. The robot walks its square by itself; the steps and the ramp are yours."
  (deco :cube -1.6 0.15 -1.6 :scale (vec3 0.8 0.3 0.8) :material (mat '(0.6 0.6 0.7)) :name "Step 1")
  (deco :cube -1.6 0.3 -2.4 :scale (vec3 0.8 0.6 0.8) :material (mat '(0.6 0.6 0.7)) :name "Step 2")
  (deco :cube 1.6 0.4 -1.6 :scale (vec3 1.0 0.1 2.6) :euler (list (rad 18) 0 0) :material (mat '(0.6 0.7 0.6))
        :name "Ramp")
  (let ((bot (make-game-object "Robot" :position (station-point 0 1.0 -1.0) :rotation (station-rotation))))
    (add-component bot 'character-controller :radius 0.25 :height 0.9)
    (create-primitive :capsule :parent bot :scale (vec3 0.5 0.45 0.5) :collider nil :material (mat '(0.9 0.5 0.2)))
    (create-primitive :cube :parent bot :position (vec3 0 0.2 -0.22) :scale (vec3 0.3 0.1 0.1) :collider nil
                            :material (mat '(0.1 0.1 0.1) :emission '(0.2 0.8 1.0)))
    (let ((corners (list (vec3 -0.6 0 -0.6) (vec3 0.6 0 -0.6) (vec3 0.6 0 -2.2) (vec3 -0.6 0 -2.2))) (k 0) (fall 0.0))
      (start-routine bot
                     (each-frame
                      (lambda (dt)
                        (let* ((cc (get-component bot 'character-controller))
                               (target (station-point (vx (nth k corners)) 0 (vz (nth k corners))))
                               (d (v- target (world-position bot))) (flat (vec3 (vx d) 0 (vz d))))
                          (when (< (vlength flat) 0.15) (setf k (mod (1+ k) 4)))
                          (when (> (vlength flat) 1e-4)
                            (setf (world-rotation bot) (quat-look-rotation flat)))
                          (setf fall (if (is-grounded cc) -1.0 (- fall (* 9.81 dt))))
                          (move cc (v* (v+ (v* (vnormalize-safe flat) 1.2) (vec3 0 fall 0)) dt)))))))))

(defun vnormalize-safe (v) (if (> (vlength-sq v) 1e-10) (vnormalize v) (vec3 0 0 0)))

(defstation st-animation "Animation"
  "Tweens with easing (each cube eases its own way: linear, out-cubic, in-out-sine, out-back, out-bounce, out-elastic),
a colour tween, and a keyframed clip on curves (the hopping block). Button: play them again."
  (let ((eases '(:linear :out-cubic :in-out-sine :out-back :out-bounce :out-elastic)) (cubes '()))
    (loop for e in eases for i from 0
          for y = (- 1.85 (* 0.28 i))
          do (let ((c (deco :cube -1.8 y -1.8 :scale 0.2 :collider nil :material (mat '(0.3 0.7 1.0)))))
               (push (cons c y) cubes)
               (label (string-downcase (symbol-name e)) -2.4 y -1.8 :size 0.05 :width 0.7 :align :right)))
    (setf cubes (nreverse cubes))
    (flet ((go-all ()
             (loop for (c . y) in cubes for e in eases
                   do (stop-routines c)
                      (setf (local-position c) (vec3 -1.8 y -1.8))
                      (tween-local-position c (vec3 0.2 y -1.8) 1.6 :ease e :loops -1 :ping-pong t))))
      (go-all)
      (make-button "Again" -0.8 0.6 0.4 #'go-all))
    (let ((lamp (deco :sphere 1.2 2.0 -1.8 :scale 0.35 :collider nil :material (mat '(1 0.3 0.3)))))
      (tween-color (mesh-renderer-material (get-component lamp 'mesh-renderer)) '(0.3 0.4 1.0) 1.5
                   :loops -1 :ping-pong t))
    (let* ((hopper (deco :cube 1.2 0.4 -1.6 :scale 0.4 :collider nil :material (mat '(0.95 0.8 0.3)) :name "Hopper"))
           (clip (make-clip "hop" (list (make-track "" :position
                                                    (make-curve (list (list 0 (vec3 1.2 0.4 -1.6)) (list 0.4 (vec3 1.2 1.3 -1.6))
                                                                      (list 0.8 (vec3 1.2 0.4 -1.6)) (list 1.6 (vec3 1.2 0.4 -1.6)))
                                                                :kind :vector)))
                            :wrap :loop)))
      (add-component hopper 'animation :clips (list clip)))))

(defstation st-particles "Particles"
  "Particle systems: a fountain (a cone, gravity, colour over life), a fire (additive, rising), and a burst of sparks
on the button (EMIT)."
  (let ((f (make-game-object "Fountain" :parent *here* :position (vec3 -1.4 0.2 -1.6))))
    (add-component f 'particle-system :rate 50 :lifetime '(1.0 1.5) :speed '(3.0 4.0) :size '(0.05 0.1)
                                      :shape '(:cone 10 0.05) :gravity 1.0
                                      :colors (list (list 0 (vec4 0.6 0.8 1.0 0.9)) (list 1 (vec4 0.4 0.6 1.0 0.0)))))
  (let ((fire (make-game-object "Fire" :parent *here* :position (vec3 0.2 0.2 -1.6))))
    (add-component fire 'particle-system :rate 70 :lifetime '(0.6 1.0) :speed '(0.6 1.2) :size '(0.15 0.3)
                                         :shape '(:sphere 0.15) :gravity -0.3 :additive t
                                         :colors (list (list 0 (vec4 1.0 0.7 0.2 0.9)) (list 1 (vec4 0.8 0.1 0.0 0.0))))
    (add-component fire 'light :kind :point :color (vec3 1 0.5 0.2) :intensity 1.5 :range 3))
  (let ((sparks (make-game-object "Sparks" :parent *here* :position (vec3 1.6 1.2 -1.6))))
    (add-component sparks 'particle-system :rate 0 :lifetime '(0.4 0.9) :speed '(2 4) :size '(0.03 0.06)
                                           :shape '(:sphere 0.05) :gravity 1.0 :additive t
                                           :colors (list (list 0 (vec4 1 1 0.6 1)) (list 1 (vec4 1 0.4 0.1 0))))
    (make-button "Sparks" 1.6 0.6 -0.6 (lambda () (emit (get-component sparks 'particle-system) 80)))))

(defstation st-routines "Routines"
  "Coroutines made of parts: a traffic light runs (SEQ (WAIT 2) ...) forever; the button starts a countdown made of
(REPEAT 5 (SEQ (CALL ...) (WAIT 1))) that a second press can't overlap."
  (let* ((lamps (loop for c in '((1 0.2 0.2) (1 0.8 0.2) (0.2 1 0.3)) for i from 0
                      collect (deco :sphere -1.2 (- 1.65 (* 0.42 i)) -1.8 :scale 0.35 :collider nil
                                    :material (mat '(0.2 0.2 0.2)))))
         (colors '((1 0.2 0.2) (1 0.8 0.2) (0.2 1 0.3))))
    (deco :cube -1.2 1.23 -1.95 :scale (vec3 0.5 1.3 0.2) :collider nil :material (mat '(0.15 0.15 0.15)))
    (flet ((only (k) (loop for l in lamps for c in colors for i from 0
                           do (let ((m (mesh-renderer-material (get-component l 'mesh-renderer))))
                                (setf (material-emission m) (if (= i k) (apply #'vec3 c) (vec3 0 0 0)))
                                (material-changed m)))))
      (start-routine (first lamps) (forever (seq (call (lambda () (only 2))) (wait 2.0) (call (lambda () (only 1)))
                                                 (wait 0.7) (call (lambda () (only 0))) (wait 2.0))))))
  (let* ((board (label "Ready" 1.0 1.65 -1.8 :size 0.25 :width 1.4 :background '(0.1 0.1 0.1 0.9)))
         (p (get-component board 'text-panel)))
    (make-button "Count" 1.0 0.9 -0.4
                 (let ((running nil))
                   (lambda () (unless (routine-running-p running)
                              (let ((n 6))
                                (setf running (start-routine board (seq (repeat 5 (seq (call (lambda () (setf (text-panel-text p)
                                                                                                 (format nil "~D" (decf n)))))
                                                                         (wait 1.0)))
                                                          (call (lambda () (setf (text-panel-text p) "Go!")))))))))))))

(defstation st-prefabs "Prefabs"
  "A prefab is a game object out of the scene; INSTANTIATE copies it, components and children. The button makes a
little tower from one; DESTROY with a delay takes each away after 15 s."
  (let ((prefab (create-primitive :cube :scene nil :scale (vec3 0.3 0.3 0.3) :material (mat '(0.6 0.4 0.9)))))
    (setf (name prefab) "Block")
    (add-component prefab 'rigidbody :mass 0.4)
    (create-primitive :sphere :scene nil :parent prefab :position (vec3 0 0.75 0) :scale 0.6 :collider nil
                              :material (mat '(1 1 1) :emission '(0.5 0.4 0.9)))
    (press (get-component
            (make-button "Spawn" 0 0.9 0.2
                 (lambda () (dotimes (i 3)
                              (let ((b (instantiate prefab :position (station-point (- (random 0.6) 0.3) (+ 1.0 (* 0.5 i)) -1.6)
                                                           :rotation (station-rotation (random 3.0)))))
                                (add-component b 'xr-grabbable)
                                (destroy b 15)))))
            'button))))

(defstation st-audio "Sound"
  "Clips made from numbers: tones, a plucked string, noise. A source can be spatial: the orbiting ball plucks, and in
headphones you hear where it is."
  (let ((notes '(523.25 587.33 659.25 783.99 880.0)))
    (loop for f in notes for i from 0
          do (let ((clip (pluck-clip f :seconds 0.5)) (x (+ -1.6 (* 0.8 i))))
               (make-button (format nil "~D Hz" (round f)) x 0.9 -0.2
                            (lambda () (play-clip-at-point clip (station-point x 1 0) :volume 0.7))
                            :width 0.6))))
  (make-button "Tone" -0.8 1.15 -0.2 (let ((c (tone-clip 440 :seconds 0.6)))
                                      (lambda () (play-clip-at-point c (station-point 0 1 0) :volume 0.5))) :width 0.6)
  (make-button "Noise" 0.8 1.15 -0.2 (let ((c (noise-clip :seconds 0.4 :decay 6.0)))
                                       (lambda () (play-clip-at-point c (station-point 0 1 0) :volume 0.5))) :width 0.6)
  (let* ((pivot (make-game-object "Pivot" :parent *here* :position (vec3 0 1.8 -1.8)))
         (ball (create-primitive :sphere :parent pivot :position (vec3 1.5 0 0) :scale 0.25 :collider nil
                                         :material (mat '(0.4 1 0.6) :emission '(0.1 0.4 0.2))))
         (src (add-component ball 'audio-source :clip (pluck-clip 392 :seconds 0.4) :spatial t :volume 0.6)))
    (start-routine pivot (each-frame (lambda (dt) (rotate pivot (vec3 0 1 0) (* 1.0 dt)))))
    (start-routine ball (forever (seq (wait 1.0) (call (lambda () (play-source src))))))))

(defparameter *house-obj* "# a house
o Walls
v -0.5 0 -0.5
v 0.5 0 -0.5
v 0.5 0 0.5
v -0.5 0 0.5
v -0.5 0.6 -0.5
v 0.5 0.6 -0.5
v 0.5 0.6 0.5
v -0.5 0.6 0.5
f 1 2 6 5
f 2 3 7 6
f 3 4 8 7
f 4 1 5 8
o Roof
v -0.6 0.6 -0.6
v 0.6 0.6 -0.6
v 0.6 0.6 0.6
v -0.6 0.6 0.6
v 0 1.0 -0.6
v 0 1.0 0.6
f 9 12 14 13
f 11 10 13 14
f 12 11 14
f 10 9 13
")

(defstation st-assets "Assets"
  "Meshes from files: the house is OBJ text (PARSE-OBJ-STRING), its walls and roof separate objects; the bouncing
triangle is a glTF document with an animation clip, read by PARSE-GLTF-OCTETS. LOAD-OBJ and LOAD-GLTF read files."
  (let ((parts (parse-obj-string *house-obj*))
        (root (make-game-object "House" :parent *here* :position (vec3 -1.0 0.2 -1.6) :scale 1.4)))
    (loop for (object nil mesh) in parts
          do (let ((o (make-game-object object :parent root)))
               (add-component o 'mesh-renderer :mesh mesh
                                               :material (mat (if (string= object "Roof") '(0.7 0.3 0.2) '(0.9 0.85 0.7))
                                                              :cull :none))))
    (start-routine root (each-frame (lambda (dt) (rotate root (vec3 0 1 0) (* 0.4 dt))))))
  (multiple-value-bind (root clips) (parse-gltf-octets (map '(vector (unsigned-byte 8)) #'char-code (%gltf-text)))
    (declare (ignore clips))
    (let ((tri (instantiate root :parent *here*)))
      (setf (local-position tri) (vec3 1.0 0.5 -1.6) (local-scale tri) (vec3 1.2 1.2 1.2)))))

(defun %b64 (octets)
  (let ((chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (out)
      (loop for i from 0 below (length octets) by 3
            do (let* ((n (min 3 (- (length octets) i)))
                      (v (logior (ash (aref octets i) 16) (ash (if (> n 1) (aref octets (+ i 1)) 0) 8)
                                 (if (> n 2) (aref octets (+ i 2)) 0))))
                 (dotimes (k 4) (write-char (if (<= k n) (char chars (ldb (byte 6 (- 18 (* 6 k))) v)) #\=) out)))))))

(defun %le-floats (&rest xs)
  (let ((out (make-array (* 4 (length xs)) :element-type '(unsigned-byte 8))))
    (loop for x in xs for i from 0
          do (let ((b (let ((x (float x 1.0)))
                        (if (zerop x) 0 (multiple-value-bind (m e s) (integer-decode-float x)
                                          (logior (if (minusp s) (ash 1 31) 0) (ash (+ e 150) 23) (logand m #x7FFFFF)))))))
               (dotimes (k 4) (setf (aref out (+ (* 4 i) k)) (ldb (byte 8 (* 8 k)) b)))))
    out))

(defun %gltf-text ()
  "A glTF document: a two-sided triangle on a node that bounces on a clip, its buffer a data: URI."
  (let ((bin (concatenate '(vector (unsigned-byte 8))
                          (%le-floats -0.5 0 0  0.5 0 0  0 0.9 0)                ; 0: positions, 36 bytes
                          (%le-floats 0 0.5 1)                                     ; 36: times, 12
                          (%le-floats 0 0 0  0 0.6 0  0 0 0))))                    ; 48: translations, 36
    (format nil "{\"asset\":{\"version\":\"2.0\"},\"scene\":0,\"scenes\":[{\"nodes\":[0]}],
\"nodes\":[{\"name\":\"Bouncer\",\"mesh\":0}],
\"meshes\":[{\"name\":\"tri\",\"primitives\":[{\"attributes\":{\"POSITION\":0},\"material\":0}]}],
\"materials\":[{\"name\":\"teal\",\"pbrMetallicRoughness\":{\"baseColorFactor\":[0.2,0.8,0.8,1]},\"doubleSided\":true}],
\"buffers\":[{\"byteLength\":~D,\"uri\":\"data:application/octet-stream;base64,~A\"}],
\"bufferViews\":[{\"buffer\":0,\"byteOffset\":0,\"byteLength\":36},{\"buffer\":0,\"byteOffset\":36,\"byteLength\":12},
 {\"buffer\":0,\"byteOffset\":48,\"byteLength\":36}],
\"accessors\":[{\"bufferView\":0,\"componentType\":5126,\"count\":3,\"type\":\"VEC3\",\"min\":[-0.5,0,0],\"max\":[0.5,0.9,0]},
 {\"bufferView\":1,\"componentType\":5126,\"count\":3,\"type\":\"SCALAR\",\"min\":[0],\"max\":[1]},
 {\"bufferView\":2,\"componentType\":5126,\"count\":3,\"type\":\"VEC3\"}],
\"animations\":[{\"name\":\"bounce\",\"channels\":[{\"sampler\":0,\"target\":{\"node\":0,\"path\":\"translation\"}}],
 \"samplers\":[{\"input\":1,\"output\":2,\"interpolation\":\"LINEAR\"}]}]}" (length bin) (%b64 bin))))

(defstation st-cameras "Cameras"
  "Every view is a CAMERA: perspective or orthographic, with a viewport (part of the screen) and a depth (drawing
order). The button puts a map camera, looking straight down, in the corner of a window."
  (deco :cube 0 0.6 -1.8 :scale (vec3 1.2 1.2 0.1) :material (mat '(0.2 0.2 0.25)))
  (deco :cube -0.25 1.0 -1.7 :scale (vec3 0.5 0.3 0.15) :collider nil :material (mat '(0.1 0.1 0.1)) :name "Camera body")
  (deco :cylinder -0.25 1.0 -1.55 :euler (list (rad 90) 0 0) :scale (vec3 0.18 0.1 0.18) :collider nil
        :material (mat '(0.05 0.05 0.05) :specular 0.9) :name "Lens")
  (make-button "Map" 0.0 0.9 0.0
               (lambda ()
                 (let ((m (find-object "Map camera")))
                   (if m
                       (set-active m (not (active-self m)))
                       (let ((map (make-game-object "Map camera" :position (vec3 0 45 0))))
                         (look-at map (vec3 0 0 0) (vec3 0 0 -1))
                         (add-component map 'camera :orthographic t :ortho-size 22 :depth 1
                                                    :viewport (vec4 0.74 0.02 0.24 0.34)
                                                    :clear-color (vec3 0.1 0.12 0.16))))))))

(defstation st-input "Input"
  "What the platform says, read each frame: keys, the mouse, a game controller, fingers on glass, and a headset's
hands -- their triggers, grips and sticks, or bare hands' pinch and fist."
  (let* ((board (label "" 0 1.5 -1.8 :size 0.07 :width 2.6 :align :left))
         (p (get-component board 'text-panel)) (left 0.0))
    (start-routine board
                   (each-frame
                    (lambda (dt)
                      (when (<= (decf left dt) 0)
                        (setf left 0.2)
                        (setf (text-panel-text p) (%input-report))))))))

(defun %input-report ()
  (with-output-to-string (s)
    (format s "keys: ~{~(~A~)~^ ~}~%" (let ((ks '())) (maphash (lambda (k v) (when v (push k ks))) (stage::in-held *input*))
                                        (subseq (sort ks #'string<) 0 (min 10 (length ks)))))
    (format s "mouse: ~,0F ~,0F~@[  ~(~{~A~^ ~}~)~]~@[  locked~]~%" (vx (mouse-position)) (vy (mouse-position))
            (stage::in-buttons *input*) (cursor-locked))
    (format s "axes: horizontal ~,2F  vertical ~,2F~%" (axis :horizontal) (axis :vertical))
    (format s "touches: ~D~%" (touch-count))
    (if (gamepad-connected-p)
        (format s "controller: left ~,2F ~,2F  right ~,2F ~,2F~%" (gamepad-axis :left-x) (gamepad-axis :left-y)
                (gamepad-axis :right-x) (gamepad-axis :right-y))
        (format s "controller: none~%"))
    (if (xr-active-p)
        (dolist (h '(:left :right))
          (if (xr-hand-tracking-p h)
              (format s "~(~A~) hand: bare, pinch ~,2F fist ~,2F~%" h (xr-pinch h) (xr-fist h))
              (format s "~(~A~): trigger ~,2F grip ~,2F stick ~,2F ~,2F~%" h (xr-trigger h) (xr-squeeze h)
                      (vx (xr-stick h)) (vy (xr-stick h)))))
        (format s "headset: off"))))

(defstation st-text "Text"
  "TEXT-PANEL draws words into a texture on a quad, wrapped to a width, left, centred or right, any colour, with or
without a backing. It draws again only when its text changes -- the clock below changes once a second."
  (label "left" -1.2 1.85 -1.8 :size 0.12 :width 1.0 :align :left)
  (label "centre" 0.0 1.85 -1.8 :size 0.12 :width 1.0 :align :center)
  (label "right" 1.2 1.85 -1.8 :size 0.12 :width 1.0 :align :right)
  (label "Big" -1.0 1.3 -1.8 :size 0.35 :width 1.2 :color '(1 0.8 0.3) :background nil)
  (label "small print, no backing, wrapped to fit the width it has been given" 0.6 1.35 -1.8 :size 0.05 :width 1.0
         :background nil :color '(0.8 0.9 1.0) :align :left)
  (let* ((clock (label "0:00" 0 0.7 -1.8 :size 0.2 :width 1.2 :background '(0.1 0.3 0.2 0.9)))
         (p (get-component clock 'text-panel)))
    (start-routine clock (forever (seq (call (lambda () (let ((s (floor (time-since-start))))
                                                          (setf (text-panel-text p) (format nil "~D:~2,'0D" (floor s 60) (mod s 60))))))
                                       (wait 1.0))))))

(defun %hand-report (h)
  (format nil "~(~A~): ~A~@[  holding ~A~]" h
          (if (xr-hand-tracking-p h)
              (format nil "bare  pinch ~3D%  fist ~3D%" (round (* 100 (xr-pinch h))) (round (* 100 (xr-fist h))))
              (format nil "trigger ~3D%  grip ~3D%" (round (* 100 (xr-trigger h))) (round (* 100 (xr-squeeze h)))))
          (let ((o (xr-held h))) (and o (name o)))))

(defun %hands-report ()
  (if (xr-active-p)
      (format nil "~A~%~A~%session ~(~A~), recentred ~D" (%hand-report :left) (%hand-report :right)
              (xr-session-state) (xr-recenters))
      "Put on a headset to use this station."))

(defstation st-vr "In a headset"
  "Take things with the grip -- the cups come to your hand from afar -- and throw them. Point with a trigger and pull to
press buttons (you feel it). The left stick aims a teleport; the right turns. Bare hands: pinch to point and press,
make a fist to grab. The buttons change how you get about."
  (deco :cube 0 0.45 -1.4 :scale (vec3 2.4 0.9 0.8) :material (mat '(0.55 0.4 0.3)) :name "Table")
  (dotimes (i 4)
    (let ((c (solid :cylinder (+ -0.9 (* 0.6 i)) 1.05 -1.4 :scale (vec3 0.16 0.12 0.16) :mass 0.3
                    :material (mat (list 0.9 (* 0.2 i) (- 1 (* 0.2 i))) :specular 0.5) :name "Cup")))
      (add-component c 'xr-grabbable :reach 5.0)))
  (let ((meter (label "" 0 1.75 -1.8 :size 0.07 :width 2.4 :align :left)) (left 0.0))
    (start-routine meter
                   (each-frame (lambda (dt)
                                 (when (<= (decf left dt) 0)
                                   (setf left 0.1)
                                   (setf (text-panel-text (get-component meter 'text-panel)) (%hands-report)))))))
  (flet ((loco () (get-component (find-object "Visitor") 'xr-locomotion)))
    (make-button "Teleport" -0.9 1.3 -0.6 (lambda () (setf (xr-locomotion-move (loco)) :teleport)) :width 0.55)
    (make-button "Walk" -0.3 1.3 -0.6 (lambda () (setf (xr-locomotion-move (loco)) :smooth)) :width 0.55)
    (make-button "Snap turn" 0.3 1.3 -0.6 (lambda () (setf (xr-locomotion-turn (loco)) :snap)) :width 0.55)
    (make-button "Smooth turn" 0.9 1.3 -0.6 (lambda () (setf (xr-locomotion-turn (loco)) :smooth)) :width 0.55)))

;;; ---- the scene ---------------------------------------------------------------------------------------------------

(defun make-storybook (&key touch (vr t))
  "The storybook scene, made current.  TOUCH: steered by thumbs.  VR: a headset rig on the visitor."
  (sounds)
  (setf *click* (pluck-clip 1760 :seconds 0.08) *whoosh* (noise-clip :seconds 0.25 :decay 10.0))
  (let ((scene (make-scene "Storybook" :ambient (vec3 0.25 0.26 0.3) :clear-color (vec3 0.42 0.55 0.7))))
    (setf (scene-fog scene) (list 30.0 80.0 (vec3 0.42 0.55 0.7)))
    (let ((sun (make-game-object "Sun")))
      (setf (world-rotation sun) (quat-look-rotation (vec3 -0.3 -1.0 -0.4)))
      (add-component sun 'light :color (vec3 1.0 0.96 0.9) :intensity 1.0))
    (create-primitive :plane :scale 5 :material (make-material :texture (checker-texture :size 128 :squares 2
                                                                                      :a '(128 150 128) :b '(108 130 110))
                                                              :tiling (vec2 25 25) :specular 0.05))
    (make-hub)
    (build-stations)
    ;; THE VISITOR: walks (a character controller), sees (the eye), and in a headset its rig
    (let ((v (make-game-object "Visitor" :position (vec3 0 1.0 5.5) :tag "Player")))
      (add-component v 'character-controller :radius 0.35 :height 1.8)
      (add-component v 'visitor :touch touch)
      (let ((eye (make-game-object "Eye" :parent v :position (vec3 0 0.7 0) :tag "MainCamera")))
        (add-component eye 'camera :fov (rad 70) :far 200)
        (add-component eye 'audio-listener)
        (let ((stats (make-game-object "Stats" :parent eye :position (vec3 -0.42 -0.26 -0.8))))
          (add-component stats 'text-panel :size 0.03 :width 0.36)
          (add-component stats 'stats-panel)
          (set-active stats nil)))
      (when vr
        (let ((rig (make-game-object "XR Rig" :parent v :position (vec3 0 -0.9 0))))
          (add-component rig 'xr-rig :flat-camera nil)
          (add-component rig 'xr-pointer :hand :left)
          (add-component rig 'xr-pointer :hand :right)
          (add-component v 'xr-locomotion :move :teleport)
          ;; the numbers on the left wrist: above the controller, turned to the eye
          (let* ((hand (xr-rig-left-hand (get-component rig 'xr-rig)))
                 (wrist (make-game-object "Wrist stats" :parent hand :position (vec3 0 0.06 0.08)
                                                        :euler (list (rad -50) 0 0))))
            (add-component wrist 'text-panel :size 0.018 :width 0.26)
            (add-component wrist 'stats-panel)))))
    scene))
