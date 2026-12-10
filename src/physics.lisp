;;;; physics.lisp -- rigid bodies, colliders, contacts and queries: Unity's 3D physics in Lisp.
;;;;
;;;;   (add-component cube 'box-collider)                    a static box (no rigidbody: it never moves by itself)
;;;;   (add-component cube 'rigidbody :mass 2.0)             now it falls, collides, bounces, is pushed
;;;;   (add-component ground 'plane-collider)                an endless floor through the object, facing its up
;;;;   (raycast (vec3 0 5 0) (vec3 0 -1 0))                  -> a RAYCAST-HIT, or NIL
;;;;   (move (get-component player 'character-controller) (v* walk (delta-time)))
;;;;
;;;; Each scene gets a PHYSICS-WORLD the first time a collider or rigidbody joins it.  It steps in the fixed step
;;;; (*FIXED-STEP-HOOKS*), after FIXED-UPDATE: forces and gravity, then the colliders in the world (broadphase sort
;;;; and sweep, then shape against shape), a sequential-impulse solver (friction, restitution, Baumgarte position
;;;; correction, warm started from the last step's impulses), then the bodies' new places written to their
;;;; transforms.  Bodies are read back from the transforms each step, so moving a transform moves the body.
;;;;
;;;; Shapes: sphere, oriented box, capsule, infinite plane.  Colliders take their object's scale (LOSSY-SCALE).  A
;;;; collider belongs to the rigidbody on its own object or the nearest one above it (a compound body); with none it
;;;; is static.  A kinematic rigidbody is moved by its transform (or MOVE-POSITION) and pushes dynamic ones.
;;;;
;;;; Callbacks, to every component on both objects (and on the rigidbody's object, if the collider is on a child):
;;;; ON-COLLISION-ENTER / -STAY / -EXIT with a COLLISION (the other collider, rigidbody and object, the contact
;;;; points, the relative velocity, the impulse), ON-TRIGGER-ENTER / -STAY / -EXIT with the other collider.  A
;;;; contact's normal points from the other collider toward the one being told.
;;;;
;;;; Simplifications: a body's centre of mass is its object's origin; its inertia comes from its first collider
;;;; (sphere, box or capsule, the collider's own rotation and offset ignored); FREEZE-ROTATION and FREEZE-POSITION
;;;; are about the world's axes; no sleeping, no continuous collision (a fast thin thing can pass through).

(in-package #:stage)

(defexport rigidbody rigidbody-mass rigidbody-drag rigidbody-angular-drag rigidbody-use-gravity rigidbody-is-kinematic
  rigidbody-freeze-position rigidbody-freeze-rotation rigidbody-velocity rigidbody-angular-velocity
  collider collider-is-trigger collider-center collider-friction collider-bounciness collider-attached-rigidbody
  collider-bounds sphere-collider sphere-collider-radius box-collider box-collider-size capsule-collider
  capsule-collider-radius capsule-collider-height capsule-collider-axis plane-collider
  physics-world physics-gravity physics-iterations ignore-layer-collision layer-collision-ignored-p physics-step
  collision collision-collider collision-rigidbody collision-game-object collision-contacts
  collision-relative-velocity collision-impulse
  contact-point contact-point-point contact-point-normal contact-point-separation
  raycast raycast-all raycast-hit raycast-hit-point raycast-hit-normal raycast-hit-distance raycast-hit-collider
  raycast-hit-rigidbody raycast-hit-game-object
  overlap-sphere overlap-box check-sphere
  add-force add-relative-force add-torque add-force-at-position add-explosion-force move-position move-rotation
  point-velocity
  character-controller character-controller-slope-limit character-controller-step-offset
  character-controller-skin-width character-controller-velocity character-controller-collision-flags move is-grounded
  spring-joint spring-joint-connected-body spring-joint-anchor spring-joint-connected-anchor spring-joint-spring
  spring-joint-damper spring-joint-rest-length)

;;; ---- components --------------------------------------------------------------------------------------------------

(defcomponent rigidbody ()
  ((mass 1.0) (drag 0.0) (angular-drag 0.05) (use-gravity t) (is-kinematic nil)
   (freeze-position '() :documentation "World axes the body does not move along: a list of :X :Y :Z.")
   (freeze-rotation '() :documentation "World axes the body does not turn about: a list of :X :Y :Z.")
   (velocity (vec3) :transient t)
   (angular-velocity (vec3) :transient t)
   (force (vec3) :transient t :accessor %rb-force)
   (torque (vec3) :transient t :accessor %rb-torque)
   (prev-position nil :transient t :accessor %rb-prev-position)
   (prev-rotation nil :transient t :accessor %rb-prev-rotation)
   ;; (epoch mass collider params scale moments): %BODY-MOMENTS's answer while all of those hold
   (moments-cache nil :transient t :accessor %rb-moments-cache))
  (:documentation "Makes its object move by forces, gravity and collisions."))

(defvar *collider-ids* 0)

(defcomponent collider ()
  ((is-trigger nil :documentation "Detects overlaps (ON-TRIGGER-*) without colliding.")
   (center (vec3) :documentation "The shape's middle, in the object's own space.")
   (friction 0.6) (bounciness 0.0)
   (id 0 :transient t :accessor %collider-id)
   ;; (epoch . rigidbody) and (world-matrix params shape): what %BUILD-SHAPE found last, while still true
   (rb-cache nil :transient t :accessor %collider-rb-cache)
   (shape-cache nil :transient t :accessor %collider-shape-cache)))

(defmethod initialize-instance :after ((c collider) &key)
  (setf (%collider-id c) (incf *collider-ids*)))

(defcomponent sphere-collider (collider) ((radius 0.5)))
(defcomponent box-collider (collider) ((size (vec3 1 1 1))))
(defcomponent capsule-collider (collider)
  ((radius 0.5) (height 2.0 :documentation "End to end, hemispheres included.") (axis :y)))
(defcomponent plane-collider (collider) ()
  (:documentation "An endless plane through the object, facing its up; everything below it is inside.  Static."))

(defcomponent character-controller (capsule-collider)
  ((slope-limit (rad 45)) (step-offset 0.3) (skin-width 0.02)
   (velocity (vec3) :transient t)
   (collision-flags '() :transient t)
   (grounded nil :transient t))
  (:documentation "Unity's CharacterController: a vertical capsule moved by MOVE, sliding along what it meets.  Not
   a rigidbody; rigidbodies bump into it as into a static capsule."))

(defcomponent spring-joint ()
  ((connected-body nil :documentation "A rigidbody, or NIL for a fixed point in the world (CONNECTED-ANCHOR).")
   (anchor (vec3) :documentation "Where the spring holds this body, in its own space.")
   (connected-anchor (vec3) :documentation "Where it holds the other: its own space, or the world's with no body.")
   (spring 10.0) (damper 0.2)
   (rest-length nil :documentation "NIL: the distance when the joint first steps."))
  (:requires rigidbody))

(defun is-grounded (cc) (character-controller-grounded cc))

;;; ---- the world ---------------------------------------------------------------------------------------------------

(defstruct (pw (:constructor %make-pw))
  (gravity (vec3 0 -9.81 0))
  (iterations 10)
  (colliders '()) (bodies '()) (joints '())
  (masks (make-array 32 :initial-element #xFFFFFFFF))
  (pairs (make-hash-table :test 'equal))         ; (id . id) -> pair record, the last step's touching pairs
  (cache (make-hash-table :test 'equal)))        ; (id . id) -> ((point jn jt1 jt2) ...), for warm starting

(defun physics-world (&optional (scene *scene*))
  "SCENE's physics world, made the first time it is asked for."
  (or (scene-physics scene) (setf (scene-physics scene) (%make-pw))))

(defun physics-gravity (&optional (scene *scene*)) (pw-gravity (physics-world scene)))
(defun (setf physics-gravity) (g &optional (scene *scene*)) (setf (pw-gravity (physics-world scene)) (vcopy g)))
(defun physics-iterations (&optional (scene *scene*)) (pw-iterations (physics-world scene)))
(defun (setf physics-iterations) (n &optional (scene *scene*)) (setf (pw-iterations (physics-world scene)) n))

(defun %layer-number (l) (if (integerp l) l (layer-index l)))

(defun ignore-layer-collision (a b &optional (ignore t) (scene *scene*))
  "Whether things on layer A and things on layer B (names or numbers) pass through each other."
  (let ((m (pw-masks (physics-world scene))) (a (%layer-number a)) (b (%layer-number b)))
    (setf (aref m a) (if ignore (logandc2 (aref m a) (ash 1 b)) (logior (aref m a) (ash 1 b)))
          (aref m b) (if ignore (logandc2 (aref m b) (ash 1 a)) (logior (aref m b) (ash 1 a))))
    ignore))

(defun layer-collision-ignored-p (a b &optional (scene *scene*))
  (not (logbitp (%layer-number b) (aref (pw-masks (physics-world scene)) (%layer-number a)))))

(defmethod %component-added ((c collider) scene) (pushnew c (pw-colliders (physics-world scene))))
(defmethod %component-added ((c rigidbody) scene) (pushnew c (pw-bodies (physics-world scene))))
(defmethod %component-added ((c spring-joint) scene) (pushnew c (pw-joints (physics-world scene))))
(defmethod %component-removed ((c collider) scene)
  (let ((w (scene-physics scene))) (when w (setf (pw-colliders w) (remove c (pw-colliders w))))))
(defmethod %component-removed ((c rigidbody) scene)
  (let ((w (scene-physics scene))) (when w (setf (pw-bodies w) (remove c (pw-bodies w))))))
(defmethod %component-removed ((c spring-joint) scene)
  (let ((w (scene-physics scene))) (when w (setf (pw-joints w) (remove c (pw-joints w))))))

;;; ---- public structures -------------------------------------------------------------------------------------------

(defstruct (contact-point (:constructor %make-contact-point (point normal separation)))
  point normal separation)

(defstruct (collision (:constructor %make-collision))
  collider rigidbody game-object contacts relative-velocity impulse)

(defstruct (raycast-hit (:constructor %make-raycast-hit))
  point normal distance collider rigidbody game-object)

;;; ---- shapes: a collider as it is in the world this step ----------------------------------------------------------

;; BOX: a box's numbers in one float vector, so the box tests run unboxed -- centre (0), axes (3, 6, 9), half extents
;; (12), then its 8 corners (15 ...), x y z each.
(defstruct (shape (:constructor %make-shape))
  kind collider rb body center axes half radius a b normal d lo hi (layer 0) trigger (friction 0.6) (bounce 0.0) box)

(defun %axis-vec (axis) (ecase axis (:x (vec3 1 0 0)) (:y (vec3 0 1 0)) (:z (vec3 0 0 1))))
(defun %axis-index (axis) (ecase axis (:x 0) (:y 1) (:z 2)))

(defun %capsule-shape (s center u half r)
  (setf (shape-kind s) :capsule (shape-center s) center (shape-radius s) r
        (shape-a s) (v- center (v* u half)) (shape-b s) (v+ center (v* u half)))
  (setf (shape-lo s) (v- (vmin (shape-a s) (shape-b s)) (vec3 r r r))
        (shape-hi s) (v+ (vmax (shape-a s) (shape-b s)) (vec3 r r r)))
  s)

(defun %box-shape (s center axes half)
  (setf (shape-kind s) :box (shape-center s) center (shape-axes s) axes (shape-half s) half)
  (let ((e (vec3)) (f (make-array 39 :element-type 'single-float :initial-element 0.0)))
    (dotimes (i 3)
      (setf (aref e i) (loop for ax in axes for j from 0 sum (* (abs (aref ax i)) (aref half j)))
            (aref f i) (f (aref center i)) (aref f (+ 12 i)) (f (aref half i)))
      (loop for ax in axes for j from 0 do (setf (aref f (+ 3 (* 3 j) i)) (f (aref ax i)))))
    (%box-corners f)
    (setf (shape-lo s) (v- center e) (shape-hi s) (v+ center e) (shape-box s) f))
  s)

(defun %box-corners (f)
  "F's corners, centre +/- each half extent along its axis, into F from 15."
  (declare (type vec f))
  (let ((k 15))
    (declare (type fixnum k))
    (dolist (sx '(-1.0 1.0) f)
      (dolist (sy '(-1.0 1.0))
        (dolist (sz '(-1.0 1.0))
          (let ((a (* sx (aref f 12))) (b (* sy (aref f 13))) (c (* sz (aref f 14))))
            (declare (type single-float a b c))
            (dotimes (i 3)
              (setf (aref f (+ k i)) (+ (aref f i) (* a (aref f (+ 3 i))) (* b (aref f (+ 6 i))) (* c (aref f (+ 9 i)))))))
          (incf k 3))))))

(defun %sphere-shape (s center r)
  (setf (shape-kind s) :sphere (shape-center s) center (shape-radius s) r
        (shape-lo s) (v- center (vec3 r r r)) (shape-hi s) (v+ center (vec3 r r r)))
  s)

(defun %collider-rb (c)
  "C's rigidbody (its own object's or the nearest parent's), cached until a component or a parent changes anywhere."
  (let ((e (%collider-rb-cache c)))
    (if (and e (eql (car e) *structure-epoch*))
        (cdr e)
        (let ((rb (get-component-in-parent c 'rigidbody)))
          (setf (%collider-rb-cache c) (cons *structure-epoch* rb))
          rb))))

(defun %collider-params (c)
  "C's own shape numbers -- its centre and size -- as a float vector, to tell whether they changed."
  (let ((ctr (collider-center c)))
    (flet ((v (&rest xs) (let ((v (make-array (+ 3 (length xs)) :element-type 'single-float)))
                           (setf (aref v 0) (f (vx ctr)) (aref v 1) (f (vy ctr)) (aref v 2) (f (vz ctr)))
                           (loop for x in xs for i from 3 do (setf (aref v i) (f x)))
                           v)))
      (etypecase c
        (sphere-collider (v (sphere-collider-radius c)))
        (box-collider (let ((z (box-collider-size c))) (v (vx z) (vy z) (vz z))))
        (capsule-collider (v (capsule-collider-radius c) (capsule-collider-height c)
                             (if (typep c 'character-controller) -1 (%axis-index (capsule-collider-axis c)))))
        (plane-collider (v))))))

(defun %same-floats-p (a b)
  (declare (type vec a b))
  (and (= (length a) (length b)) (dotimes (i (length a) t) (unless (= (aref a i) (aref b i)) (return nil)))))

(defun %params-same-p (c kind v)
  "Whether C's own shape numbers are still V, its %COLLIDER-PARAMS when its geometry (of KIND) was made: read in
   place, so a query that finds every collider's geometry made makes no vector and asks no class."
  (declare (type vec v))
  (let ((ctr (collider-center c)))
    (and (= (aref v 0) (f (vx ctr))) (= (aref v 1) (f (vy ctr))) (= (aref v 2) (f (vz ctr)))
         (case kind
           (:sphere (and (= (length v) 4) (= (aref v 3) (f (sphere-collider-radius c)))))
           (:box (and (= (length v) 6)
                      (let ((z (box-collider-size c)))
                        (and (= (aref v 3) (f (vx z))) (= (aref v 4) (f (vy z))) (= (aref v 5) (f (vz z)))))))
           (:capsule (and (= (length v) 6)
                          (= (aref v 3) (f (capsule-collider-radius c))) (= (aref v 4) (f (capsule-collider-height c)))
                          (or (= (aref v 5) -1) (= (aref v 5) (%axis-index (capsule-collider-axis c))))))
           (:plane (= (length v) 3))
           (t (%same-floats-p v (%collider-params c)))))))

(defun %shape-geometry (c go m)
  "C's shape in the world, as a SHAPE of its geometry only -- remade when its object's world matrix (a new object
   whenever it moves) or its own numbers change, else last step's."
  (let ((cache (%collider-shape-cache c)))
    (if (and cache (eq (first cache) m) (%params-same-p c (shape-kind (third cache)) (second cache)))
        (third cache)
        (let* ((params (%collider-params c)) (rot (world-rotation go)) (sc (lossy-scale go))
               (center (mat4-point m (collider-center c)))
               (s (%make-shape)))
          (etypecase c
            (sphere-collider
             (%sphere-shape s center (* (sphere-collider-radius c) (max (abs (vx sc)) (abs (vy sc)) (abs (vz sc))))))
            (box-collider
             (let ((size (box-collider-size c)))
               (%box-shape s center
                           (list (quat-rotate rot (vec3 1 0 0)) (quat-rotate rot (vec3 0 1 0)) (quat-rotate rot (vec3 0 0 1)))
                           (vec3 (abs (* 0.5 (vx size) (vx sc))) (abs (* 0.5 (vy size) (vy sc))) (abs (* 0.5 (vz size) (vz sc)))))))
            (character-controller
             (let* ((r (* (capsule-collider-radius c) (max (abs (vx sc)) (abs (vz sc)))))
                    (half (max 0.0 (- (* 0.5 (capsule-collider-height c) (abs (vy sc))) r))))
               (%capsule-shape s center (vec3 0 1 0) half r)))
            (capsule-collider
             (let* ((i (%axis-index (capsule-collider-axis c)))
                    (others (loop for k below 3 unless (= k i) collect (abs (aref sc k))))
                    (r (* (capsule-collider-radius c) (reduce #'max others)))
                    (half (max 0.0 (- (* 0.5 (capsule-collider-height c) (abs (aref sc i))) r))))
               (%capsule-shape s center (vnormalize (quat-rotate rot (%axis-vec (capsule-collider-axis c)))) half r)))
            (plane-collider
             (let ((n (vnormalize (quat-rotate rot (vec3 0 1 0)))))
               (setf (shape-kind s) :plane (shape-center s) center (shape-normal s) n (shape-d s) (- (vdot n center))
                     (shape-lo s) (vec3 most-negative-single-float most-negative-single-float most-negative-single-float)
                     (shape-hi s) (vec3 most-positive-single-float most-positive-single-float most-positive-single-float)))))
          (setf (%collider-shape-cache c) (list m params s))
          s))))

(defun %build-shape (c &optional states)
  "C as a shape in the world now; its body's state from STATES (a hash of rigidbody -> state) if given.  Its
   geometry is shared with the collider's cache: nothing changes a shape's vectors."
  (let* ((go (game-object-of c)) (g (%shape-geometry c go (world-matrix go)))
         (rb (%collider-rb c))
         (rb (and rb (not (%component-destroyed rb)) rb)))
    (%make-shape :collider c :rb rb :body (and rb states (gethash rb states))
                 :layer (layer go) :trigger (collider-is-trigger c)
                 :friction (collider-friction c) :bounce (collider-bounciness c)
                 :kind (shape-kind g) :center (shape-center g) :axes (shape-axes g) :half (shape-half g)
                 :radius (shape-radius g) :a (shape-a g) :b (shape-b g) :normal (shape-normal g) :d (shape-d g)
                 :lo (shape-lo g) :hi (shape-hi g) :box (shape-box g))))

(defun collider-attached-rigidbody (c) (get-component-in-parent c 'rigidbody))

(defun collider-bounds (c)
  "C's world-aligned bounding box now (huge for a plane)."
  (let ((s (%build-shape c))) (make-aabb (shape-lo s) (shape-hi s))))

;;; ---- narrowphase: lists of (point normal depth), the normal from A toward B ---------------------------------------

(defun %spheres (ca ra cb rb)
  (let* ((d (v- cb ca)) (dist2 (vlength-sq d)) (rr (+ ra rb)))
    (when (< dist2 (* rr rr))
      (let* ((dist (sqrt dist2)) (n (if (> dist 1e-6) (v/ d dist) (vec3 0 1 0))) (depth (- rr dist)))
        (list (list (v+ ca (v* n (- ra (* 0.5 depth)))) n depth))))))

(defun %box-local (box p)
  (let ((d (v- p (shape-center box))) (ax (shape-axes box)))
    (vec3 (vdot d (first ax)) (vdot d (second ax)) (vdot d (third ax)))))

(defun %box-world (box l)
  (let ((ax (shape-axes box)))
    (v+ (shape-center box) (v* (first ax) (vx l)) (v* (second ax) (vy l)) (v* (third ax) (vz l)))))

(defun %box-closest (box p)
  (let ((l (%box-local box p)) (h (shape-half box)))
    (%box-world box (vec3 (clampf (vx l) (- (vx h)) (vx h)) (clampf (vy l) (- (vy h)) (vy h))
                          (clampf (vz l) (- (vz h)) (vz h))))))

(defun %sphere-box (c r box)
  (let* ((p (%box-local box c)) (h (shape-half box))
         (q (vec3 (clampf (vx p) (- (vx h)) (vx h)) (clampf (vy p) (- (vy h)) (vy h)) (clampf (vz p) (- (vz h)) (vz h))))
         (diff (v- p q)) (dist2 (vlength-sq diff)))
    (cond ((> dist2 1e-12)
           (when (< dist2 (* r r))
             (let* ((dist (sqrt dist2)) (l (v/ diff dist))
                    (out (vnormalize (%box-world-dir box l))))
               (list (list (%box-world box q) (vneg out) (- r dist))))))
          (t ;; the centre inside the box: out through the nearest face
           (let ((best 0) (bd most-positive-single-float))
             (dotimes (i 3) (let ((d (- (aref h i) (abs (aref p i))))) (when (< d bd) (setf bd d best i))))
             (let* ((sgn (if (minusp (aref p best)) -1.0 1.0))
                    (out (v* (nth best (shape-axes box)) sgn)))
               (list (list (v+ c (v* out bd)) (vneg out) (+ r bd)))))))))

(defun %box-world-dir (box l)
  (let ((ax (shape-axes box))) (v+ (v* (first ax) (vx l)) (v* (second ax) (vy l)) (v* (third ax) (vz l)))))

(defun %closest-segments (p1 q1 p2 q2)
  "The nearest points of segments P1Q1 and P2Q2 (Ericson 5.1.9)."
  (let* ((d1 (v- q1 p1)) (d2 (v- q2 p2)) (r (v- p1 p2)) (a (vdot d1 d1)) (e (vdot d2 d2)) (f (vdot d2 r))
         (s 0.0) (tt 0.0))
    (cond ((and (<= a 1e-9) (<= e 1e-9)))
          ((<= a 1e-9) (setf tt (clampf (/ f e) 0.0 1.0)))
          (t (let ((c (vdot d1 r)))
               (if (<= e 1e-9)
                   (setf s (clampf (/ (- c) a) 0.0 1.0))
                   (let* ((b (vdot d1 d2)) (denom (- (* a e) (* b b))))
                     (setf s (if (> denom 1e-9) (clampf (/ (- (* b f) (* c e)) denom) 0.0 1.0) 0.0)
                           tt (/ (+ (* b s) f) e))
                     (cond ((< tt 0) (setf tt 0.0 s (clampf (/ (- c) a) 0.0 1.0)))
                           ((> tt 1) (setf tt 1.0 s (clampf (/ (- b c) a) 0.0 1.0)))))))))
    (values (v+ p1 (v* d1 s)) (v+ p2 (v* d2 tt)))))

(defun %plane-point (plane c r)
  "A sphere at C of radius R against PLANE."
  (let* ((n (shape-normal plane)) (dist (+ (vdot n c) (shape-d plane))))
    (when (< dist r)
      (list (list (v- c (v* n dist)) (vneg n) (- r dist))))))

(defun %dedupe (contacts &optional (eps 0.01))
  (let ((out '()))
    (dolist (c contacts (nreverse out))
      (let ((same (find-if (lambda (o) (< (vdistance-sq (first o) (first c)) (* eps eps))) out)))
        (cond ((null same) (push c out))
              ((> (third c) (third same)) (setf (third same) (third c))))))))

(defun %box-plane (f n d)
  "The corners of the box F below the plane N.x + D = 0."
  (declare (type vec f n) (type single-float d))
  (let ((out '()) (nn nil))
    (loop for k from 15 below 39 by 3
          do (let ((dist (+ (* (aref n 0) (aref f k)) (* (aref n 1) (aref f (+ k 1))) (* (aref n 2) (aref f (+ k 2))) d)))
               (declare (type single-float dist))
               (when (< dist 0.0)
                 (unless nn (setf nn (vneg n)))
                 (push (list (%vec (aref f k) (aref f (+ k 1)) (aref f (+ k 2))) nn (- dist)) out))))
    out))

(defun %box-sat (fa fb)
  "Separating axes between boxes FA and FB: NIL if one separates them, else (values depth nx ny nz face-p) of the
   least overlap -- a face axis unless an edge axis is clearly shallower (face contacts are steadier).  The normal
   points from A toward B."
  (declare (type vec fa fb))
  (let ((dx (- (aref fb 0) (aref fa 0))) (dy (- (aref fb 1) (aref fa 1))) (dz (- (aref fb 2) (aref fa 2)))
        (fd most-positive-single-float) (fx 0.0) (fy 0.0) (fz 0.0)
        (ed most-positive-single-float) (ex 0.0) (ey 0.0) (ez 0.0))
    (declare (type single-float dx dy dz fd fx fy fz ed ex ey ez))
    (macrolet ((radius (f lx ly lz)
                 `(+ (* (aref ,f 12) (abs (+ (* ,lx (aref ,f 3)) (* ,ly (aref ,f 4)) (* ,lz (aref ,f 5)))))
                     (* (aref ,f 13) (abs (+ (* ,lx (aref ,f 6)) (* ,ly (aref ,f 7)) (* ,lz (aref ,f 8)))))
                     (* (aref ,f 14) (abs (+ (* ,lx (aref ,f 9)) (* ,ly (aref ,f 10)) (* ,lz (aref ,f 11)))))))
               (axis (x y z face)
                 `(let ((len (sqrt (+ (* ,x ,x) (* ,y ,y) (* ,z ,z)))))
                    (declare (type single-float len))
                    (when (> len 1e-5)
                      (let* ((lx (/ ,x len)) (ly (/ ,y len)) (lz (/ ,z len))
                             (dl (+ (* dx lx) (* dy ly) (* dz lz)))
                             (overlap (- (+ (radius fa lx ly lz) (radius fb lx ly lz)) (abs dl)))
                             (sg (if (< dl 0.0) -1.0 1.0)))
                        (declare (type single-float lx ly lz dl overlap sg))
                        (when (< overlap 0.0) (return-from %box-sat nil))
                        ,(if face
                             `(when (< overlap fd) (setf fd overlap fx (* sg lx) fy (* sg ly) fz (* sg lz)))
                             `(when (< overlap ed) (setf ed overlap ex (* sg lx) ey (* sg ly) ez (* sg lz))))))))
               (cross (i j)
                 `(axis (- (* (aref fa ,(+ i 1)) (aref fb ,(+ j 2))) (* (aref fa ,(+ i 2)) (aref fb ,(+ j 1))))
                        (- (* (aref fa ,(+ i 2)) (aref fb ,j)) (* (aref fa ,i) (aref fb ,(+ j 2))))
                        (- (* (aref fa ,i) (aref fb ,(+ j 1))) (* (aref fa ,(+ i 1)) (aref fb ,j)))
                        nil)))
      (axis (aref fa 3) (aref fa 4) (aref fa 5) t)
      (axis (aref fa 6) (aref fa 7) (aref fa 8) t)
      (axis (aref fa 9) (aref fa 10) (aref fa 11) t)
      (axis (aref fb 3) (aref fb 4) (aref fb 5) t)
      (axis (aref fb 6) (aref fb 7) (aref fb 8) t)
      (axis (aref fb 9) (aref fb 10) (aref fb 11) t)
      (cross 3 3) (cross 3 6) (cross 3 9) (cross 6 3) (cross 6 6) (cross 6 9) (cross 9 3) (cross 9 6) (cross 9 9))
    (if (< ed (- (* 0.95 fd) 0.01))
        (values ed ex ey ez nil)
        (values fd fx fy fz t))))

(defun %box-inside (f x y z tol)
  "Whether the point X Y Z is in the box F, grown by TOL."
  (declare (type vec f) (type single-float x y z tol))
  (let ((px (- x (aref f 0))) (py (- y (aref f 1))) (pz (- z (aref f 2))))
    (declare (type single-float px py pz))
    (and (<= (abs (+ (* px (aref f 3)) (* py (aref f 4)) (* pz (aref f 5)))) (+ (aref f 12) tol))
         (<= (abs (+ (* px (aref f 6)) (* py (aref f 7)) (* pz (aref f 8)))) (+ (aref f 13) tol))
         (<= (abs (+ (* px (aref f 9)) (* py (aref f 10)) (* pz (aref f 11)))) (+ (aref f 14) tol)))))

(defun %box-reach (f nx ny nz)
  "How far the box F reaches from its centre along the unit direction N."
  (declare (type vec f) (type single-float nx ny nz))
  (+ (* (aref f 12) (abs (+ (* nx (aref f 3)) (* ny (aref f 4)) (* nz (aref f 5)))))
     (* (aref f 13) (abs (+ (* nx (aref f 6)) (* ny (aref f 7)) (* nz (aref f 8)))))
     (* (aref f 14) (abs (+ (* nx (aref f 9)) (* ny (aref f 10)) (* nz (aref f 11)))))))

(defun %box-corners-in (from into n nx ny nz edge sign depth out)
  "Push (point N depth) onto OUT for each corner of FROM inside INTO and past EDGE along N (SIGN 1: above it, -1:
   below), the depth no more than DEPTH."
  (declare (type vec from into) (type single-float nx ny nz edge sign depth))
  (loop for k from 15 below 39 by 3
        do (let ((x (aref from k)) (y (aref from (+ k 1))) (z (aref from (+ k 2))))
             (declare (type single-float x y z))
             (when (%box-inside into x y z 0.01)
               (let ((dp (* sign (- (+ (* nx x) (* ny y) (* nz z)) edge))))
                 (declare (type single-float dp))
                 (when (> dp 0.0) (push (list (%vec x y z) n (min dp depth)) out))))))
  out)

(defun %box-box (a b)
  (let ((fa (shape-box a)) (fb (shape-box b)))
    (declare (type vec fa fb))
    (multiple-value-bind (depth nx ny nz) (%box-sat fa fb)
      (when depth
        (let* ((nx (f nx)) (ny (f ny)) (nz (f nz)) (depth (f depth)) (n (%vec nx ny nz))
               (min-b (- (+ (* nx (aref fb 0)) (* ny (aref fb 1)) (* nz (aref fb 2))) (%box-reach fb nx ny nz)))
               (max-a (+ (+ (* nx (aref fa 0)) (* ny (aref fa 1)) (* nz (aref fa 2))) (%box-reach fa nx ny nz)))
               (out (%box-corners-in fb fa n nx ny nz max-a -1.0 depth
                                     (%box-corners-in fa fb n nx ny nz min-b 1.0 depth '()))))
          (or (%dedupe out)
              ;; edge against edge: between the deepest corners
              (flet ((deepest (f sign)
                       (declare (type vec f) (type single-float sign))
                       (let ((best 15) (bd most-negative-single-float))
                         (loop for k from 15 below 39 by 3
                               do (let ((v (* sign (+ (* nx (aref f k)) (* ny (aref f (+ k 1))) (* nz (aref f (+ k 2)))))))
                                    (when (> v bd) (setf bd v best k))))
                         best)))
                (let ((ka (deepest fa 1.0)) (kb (deepest fb -1.0)))
                  (list (list (%vec (* 0.5 (+ (aref fa ka) (aref fb kb)))
                                    (* 0.5 (+ (aref fa (+ ka 1)) (aref fb (+ kb 1))))
                                    (* 0.5 (+ (aref fa (+ ka 2)) (aref fb (+ kb 2)))))
                              n depth))))))))))

(defun %capsule-box (cap box)
  (let ((r (shape-radius cap)) (a (shape-a cap)) (b (shape-b cap)) (out '()))
    (setf out (append (%sphere-box a r box) (%sphere-box b r box)))
    (let ((p (closest-point-on-segment (shape-center box) a b)))
      (dotimes (i 3) (setf p (closest-point-on-segment (%box-closest box p) a b)))
      (when (and (> (vdistance-sq p a) 1e-4) (> (vdistance-sq p b) 1e-4))
        (setf out (append out (%sphere-box p r box)))))
    (%dedupe out)))

(defun %rank (s) (ecase (shape-kind s) (:sphere 0) (:capsule 1) (:box 2) (:plane 3)))

(defun %flip (contacts) (mapcar (lambda (c) (list (first c) (vneg (second c)) (third c))) contacts))

(defun collide (a b)
  "Where shapes A and B touch: a list of (point normal depth), the normal from A toward B; NIL if apart."
  (if (> (%rank a) (%rank b))
      (%flip (collide b a))
      (ecase (shape-kind a)
        (:sphere
         (ecase (shape-kind b)
           (:sphere (%spheres (shape-center a) (shape-radius a) (shape-center b) (shape-radius b)))
           (:capsule (%spheres (shape-center a) (shape-radius a)
                               (closest-point-on-segment (shape-center a) (shape-a b) (shape-b b)) (shape-radius b)))
           (:box (%sphere-box (shape-center a) (shape-radius a) b))
           (:plane (%plane-point b (shape-center a) (shape-radius a)))))
        (:capsule
         (ecase (shape-kind b)
           (:capsule (multiple-value-bind (p q) (%closest-segments (shape-a a) (shape-b a) (shape-a b) (shape-b b))
                       (%spheres p (shape-radius a) q (shape-radius b))))
           (:box (%capsule-box a b))
           (:plane (append (%plane-point b (shape-a a) (shape-radius a)) (%plane-point b (shape-b a) (shape-radius a))))))
        (:box
         (ecase (shape-kind b)
           (:box (%box-box a b))
           (:plane (%box-plane (shape-box a) (shape-normal b) (f (shape-d b))))))
        (:plane nil))))

;;; ---- bodies as the solver sees them ------------------------------------------------------------------------------

;; IW: the world-space inverse inertia this step, row-major 3 x 3 (INV-I turned by Q)
(defstruct (bs (:constructor %make-bs)) rb x q v w (invm 0.0) (inv-i (vec3 0 0 0)) kinematic
  (iw (make-array 9 :element-type 'single-float :initial-element 0.0)))

(defun %world-inverse-inertia (q inv-i out)
  "OUT (9 floats) := R diag(INV-I) R^T, R the rotation Q: the world inverse inertia, row-major."
  (declare (type vec q inv-i out))
  (let* ((x (aref q 0)) (y (aref q 1)) (z (aref q 2)) (w (aref q 3))
         (r00 (- 1.0 (* 2.0 (+ (* y y) (* z z))))) (r01 (* 2.0 (- (* x y) (* z w)))) (r02 (* 2.0 (+ (* x z) (* y w))))
         (r10 (* 2.0 (+ (* x y) (* z w)))) (r11 (- 1.0 (* 2.0 (+ (* x x) (* z z))))) (r12 (* 2.0 (- (* y z) (* x w))))
         (r20 (* 2.0 (- (* x z) (* y w)))) (r21 (* 2.0 (+ (* y z) (* x w)))) (r22 (- 1.0 (* 2.0 (+ (* x x) (* y y)))))
         (d0 (aref inv-i 0)) (d1 (aref inv-i 1)) (d2 (aref inv-i 2)))
    (declare (type single-float x y z w r00 r01 r02 r10 r11 r12 r20 r21 r22 d0 d1 d2))
    (macrolet ((e (i j)
                 (flet ((r (a b) (intern (format nil "R~D~D" a b) (symbol-package 'r00))))
                   `(+ (* ,(r i 0) d0 ,(r j 0)) (* ,(r i 1) d1 ,(r j 1)) (* ,(r i 2) d2 ,(r j 2))))))
      (setf (aref out 0) (e 0 0) (aref out 1) (e 0 1) (aref out 2) (e 0 2)
            (aref out 3) (e 1 0) (aref out 4) (e 1 1) (aref out 5) (e 1 2)
            (aref out 6) (e 2 0) (aref out 7) (e 2 1) (aref out 8) (e 2 2)))
    out))

(defun %iapply (q inv-i v)
  "The world-space inverse inertia (diagonal INV-I in the body's axes, turned by Q) times V."
  (quat-rotate q (v*v inv-i (quat-rotate (quat-conjugate q) v))))

(defun %body-moments (rb)
  "RB's principal moments of inertia, from its first collider (a 0.5 sphere if it has none): remembered until a
   component or parent changes anywhere, or its mass, that collider's numbers or its scale do."
  (let* ((cache (%rb-moments-cache rb))
         (col (if (and cache (eql (first cache) *structure-epoch*))
                  (third cache)
                  (find-if (lambda (c) (and (not (typep c 'plane-collider)) (eq (%collider-rb c) rb)))
                           (get-components-in-children rb 'collider))))
         (mass (f (rigidbody-mass rb)))
         (params (and col (%collider-params col)))
         (sc (if col (lossy-scale col) (vec3 1 1 1))))
    (if (and cache (eql (first cache) *structure-epoch*) (= (second cache) mass)
             (or (null col) (%same-floats-p (fourth cache) params)) (%same-floats-p (fifth cache) sc))
        (sixth cache)
        (let ((i (%body-moments-of rb col mass sc)))
          (setf (%rb-moments-cache rb) (list *structure-epoch* mass col params sc i))
          i))))

(defun %body-moments-of (rb col mass sc)
  (declare (ignore rb))
  (let* ((m (max 1e-6 mass)))
    (typecase col
      (box-collider
       (let ((x (abs (* (vx sc) (vx (box-collider-size col)))))
             (y (abs (* (vy sc) (vy (box-collider-size col)))))
             (z (abs (* (vz sc) (vz (box-collider-size col))))))
         (vec3 (* (/ m 12) (+ (* y y) (* z z))) (* (/ m 12) (+ (* x x) (* z z))) (* (/ m 12) (+ (* x x) (* y y))))))
      (capsule-collider
       (let* ((r (* (capsule-collider-radius col) (max (abs (vx sc)) (abs (vz sc)))))
              (h (* (capsule-collider-height col) (abs (vy sc))))
              (along (* 0.5 m r r)) (across (* (/ m 12) (+ (* 3 r r) (* h h))))
              (v (vec3 across across across)))
         (setf (aref v (%axis-index (capsule-collider-axis col))) along)
         v))
      (sphere-collider
       (let* ((r (* (sphere-collider-radius col) (max (abs (vx sc)) (abs (vy sc)) (abs (vz sc))))) (i (* 0.4 m r r)))
         (vec3 i i i)))
      (t (let ((i (* 0.4 m 0.25))) (vec3 i i i))))))

(defun %inv-moments (rb)
  (if (= 3 (length (intersection '(:x :y :z) (rigidbody-freeze-rotation rb))))
      (vec3 0 0 0)
      (let ((i (%body-moments rb)))
        (vec3 (if (> (vx i) 1e-12) (/ 1 (vx i)) 0) (if (> (vy i) 1e-12) (/ 1 (vy i)) 0) (if (> (vz i) 1e-12) (/ 1 (vz i)) 0)))))

(defun %freeze (v axes)
  (dolist (a axes v) (setf (aref v (%axis-index a)) 0.0)))

(defun %prepare-body (rb w dt)
  (let* ((x (world-position rb)) (q (%quat-normalize (world-rotation rb))) (bs (%make-bs :rb rb :x x :q q)))
    (if (rigidbody-is-kinematic rb)
        (let ((px (%rb-prev-position rb)) (pq (%rb-prev-rotation rb)))
          (setf (bs-kinematic bs) t
                (bs-v bs) (if px (v/ (v- x px) dt) (vec3))
                (bs-w bs) (if pq
                              (multiple-value-bind (axis angle) (quat-to-axis-angle (quat* q (quat-conjugate pq)))
                                (v* axis (/ (if (> angle +pi+) (- angle +2pi+) angle) dt)))
                              (vec3)))
          (setf (%rb-prev-position rb) x (%rb-prev-rotation rb) q
                (rigidbody-velocity rb) (vcopy (bs-v bs)) (rigidbody-angular-velocity rb) (vcopy (bs-w bs))))
        (let* ((m (f (rigidbody-mass rb))) (invm (if (> m 1e-9) (/ 1.0 m) 0.0)) (inv-i (%inv-moments rb))
               (iw (%world-inverse-inertia q inv-i (bs-iw bs)))
               (v (%step-velocity (rigidbody-velocity rb) (and (rigidbody-use-gravity rb) (pw-gravity w))
                                  (%rb-force rb) invm nil dt (f (rigidbody-drag rb))))
               (av (%step-velocity (rigidbody-angular-velocity rb) nil (%rb-torque rb) 0.0 iw dt
                                   (f (rigidbody-angular-drag rb)))))
          (%freeze v (rigidbody-freeze-position rb))
          (%freeze av (rigidbody-freeze-rotation rb))
          (setf (bs-invm bs) invm (bs-inv-i bs) inv-i (bs-v bs) v (bs-w bs) av
                (%rb-force rb) (vec3) (%rb-torque rb) (vec3))))
    bs))

(defun %step-velocity (v0 g push s m dt drag)
  "A fresh velocity: V0, plus G (or none) and PUSH scaled by S -- or, given M (9 floats, row-major), M times PUSH --
   over DT, then damped by DRAG.  The vectors may be any 3 numbers."
  (declare (type single-float s dt drag))
  (let ((px (f (elt push 0))) (py (f (elt push 1))) (pz (f (elt push 2))))
    (declare (type single-float px py pz))
    (if m
        (let ((m m))
          (declare (type vec m))
          (psetf px (+ (* (aref m 0) px) (* (aref m 1) py) (* (aref m 2) pz))
                 py (+ (* (aref m 3) px) (* (aref m 4) py) (* (aref m 5) pz))
                 pz (+ (* (aref m 6) px) (* (aref m 7) py) (* (aref m 8) pz))))
        (setf px (* px s) py (* py s) pz (* pz s)))
    (when g (setf px (+ px (f (elt g 0))) py (+ py (f (elt g 1))) pz (+ pz (f (elt g 2)))))
    (let ((k (/ 1.0 (+ 1.0 (* dt drag)))))
      (declare (type single-float k))
      (%vec (* k (+ (f (elt v0 0)) (* px dt))) (* k (+ (f (elt v0 1)) (* py dt))) (* k (+ (f (elt v0 2)) (* pz dt)))))))

;; A contact's three rows -- its normal and two tangents -- each precomputed once, where it is made: the direction D,
;; RA x D and RB x D, the inverse inertias times those (how the bodies turn for a unit impulse), so that each of the
;; solver's iterations is a few products and sums, without a vector made.  ROW-J holds them, 15 floats a row:
;; D (0), RA x D (3), RB x D (6), IA (RA x D) (9), IB (RB x D) (12).

(defconstant +row+ 15)

(defun %dynamic-p (bs) (and bs (not (bs-kinematic bs))))

(defun %row (j o bs r d sign)
  "Row O of J for the body BS (A when SIGN is 0, B when 1) at R from its centre, direction D: its terms, and its part
   of the effective mass."
  (declare (type vec j r d) (type fixnum o sign))
  (let ((p (+ o 3 (* 3 sign))) (q (+ o 9 (* 3 sign))))
    (declare (type fixnum p q))
    (setf (aref j o) (aref d 0) (aref j (+ o 1)) (aref d 1) (aref j (+ o 2)) (aref d 2)
          (aref j p) (- (* (aref r 1) (aref d 2)) (* (aref r 2) (aref d 1)))
          (aref j (+ p 1)) (- (* (aref r 2) (aref d 0)) (* (aref r 0) (aref d 2)))
          (aref j (+ p 2)) (- (* (aref r 0) (aref d 1)) (* (aref r 1) (aref d 0))))
    (if (%dynamic-p bs)
        (let ((iw (bs-iw bs)) (invm (f (bs-invm bs))))
          (declare (type vec iw) (type single-float invm))
          (dotimes (i 3)
            (setf (aref j (+ q i)) (+ (* (aref iw (* 3 i)) (aref j p)) (* (aref iw (+ (* 3 i) 1)) (aref j (+ p 1)))
                                      (* (aref iw (+ (* 3 i) 2)) (aref j (+ p 2))))))
          (+ invm (* (aref j p) (aref j q)) (* (aref j (+ p 1)) (aref j (+ q 1))) (* (aref j (+ p 2)) (aref j (+ q 2)))))
        (progn (setf (aref j q) 0.0 (aref j (+ q 1)) 0.0 (aref j (+ q 2)) 0.0) 0.0))))

(defun %m3* (m v)
  (declare (type vec m v))
  (vec3 (+ (* (aref m 0) (aref v 0)) (* (aref m 1) (aref v 1)) (* (aref m 2) (aref v 2)))
        (+ (* (aref m 3) (aref v 0)) (* (aref m 4) (aref v 1)) (* (aref m 5) (aref v 2)))
        (+ (* (aref m 6) (aref v 0)) (* (aref m 7) (aref v 1)) (* (aref m 8) (aref v 2)))))

(defmacro %dot3 (a ao b bo)
  `(+ (* (aref ,a ,ao) (aref ,b ,bo)) (* (aref ,a (+ ,ao 1)) (aref ,b (+ ,bo 1))) (* (aref ,a (+ ,ao 2)) (aref ,b (+ ,bo 2)))))

(defmacro %row-dv (j o va wa vb wb)
  "The relative velocity of B and A along row O of J: (vB + wB x rB - vA - wA x rA) . D."
  `(- (+ (%dot3 ,vb 0 ,j ,o) (%dot3 ,wb 0 ,j (+ ,o 6)))
      (+ (%dot3 ,va 0 ,j ,o) (%dot3 ,wa 0 ,j (+ ,o 3)))))

(defmacro %row-apply (j o va wa vb wb ima imb lam)
  "An impulse LAM (a variable) along row O of J: +LAM to B, -LAM to A, IMA and IMB their inverse masses (0 for a
   kinematic or static body, whose inertia terms in J are 0 too, so it takes none)."
  `(progn
     ,@(loop for i below 3
             collect `(setf (aref ,va ,i) (- (aref ,va ,i) (* ,ima ,lam (aref ,j (+ ,o ,i))))
                            (aref ,wa ,i) (- (aref ,wa ,i) (* ,lam (aref ,j (+ ,o 9 ,i))))
                            (aref ,vb ,i) (+ (aref ,vb ,i) (* ,imb ,lam (aref ,j (+ ,o ,i))))
                            (aref ,wb ,i) (+ (aref ,wb ,i) (* ,lam (aref ,j (+ ,o 12 ,i))))))
     nil))

(defun %apply-impulse (bs r p)
  "Impulse P at R from BS's centre (warm starts, joints): what the rows do, for any direction."
  (when (%dynamic-p bs)
    (v+! (bs-v bs) (v* p (bs-invm bs)))
    (v+! (bs-w bs) (%m3* (bs-iw bs) (vcross r p)))))

;;; ---- the solver --------------------------------------------------------------------------------------------------

;; J: the rows (above) -- normal, t1, t2.  S: the contact's numbers, in one float vector so that the solver reads
;; and writes them unboxed: KN KT1 KT2 (the rows' effective masses), BIAS, JN JT1 JT2 (the impulses so far), MU, and
;; IMA IMB (the bodies' inverse masses, 0 unless dynamic).  VA WA VB WB: the bodies' velocity vectors -- a static
;; side's are +STILL+'s, which every impulse leaves at zero.
(defstruct (ct (:constructor %make-ct) (:constructor %new-ct (a b ra rb n t1 t2 point va wa vb wb)))
  a b ra rb n t1 t2 point va wa vb wb
  (j (make-array (* 3 +row+) :element-type 'single-float :initial-element 0.0))
  (s (make-array 10 :element-type 'single-float :initial-element 0.0)))

(defvar +still+ (make-array 3 :element-type 'single-float :initial-element 0.0))
(defun ct-jn (c) (aref (ct-s c) 4))
(defun ct-jt1 (c) (aref (ct-s c) 5))
(defun ct-jt2 (c) (aref (ct-s c) 6))

(defparameter *baumgarte* 0.2)
(defparameter *slop* 0.01)

(defun %tangents (n)
  "Two unit vectors at right angles to the unit vector N and to each other."
  (declare (type vec n))
  (let* ((nx (aref n 0)) (ny (aref n 1)) (nz (aref n 2))
         (big (> (abs nx) 0.57))
         (ax (if big ny 0.0)) (ay (if big (- nx) nz)) (az (if big 0.0 (- ny)))
         (l (sqrt (+ (* ax ax) (* ay ay) (* az az))))
         (il (if (< l 1e-12) 0.0 (/ 1.0 l)))
         (tx (* ax il)) (ty (* ay il)) (tz (* az il)))
    (declare (type single-float nx ny nz ax ay az l il tx ty tz))
    (values (%vec tx ty tz)
            (%vec (- (* ny tz) (* nz ty)) (- (* nz tx) (* nx tz)) (- (* nx ty) (* ny tx))))))

(defun %offset (point bs)
  "POINT from BS's centre (the zero vector if no body)."
  (declare (type vec point))
  (if bs
      (let ((x (bs-x bs)))
        (declare (type vec x))
        (%vec (- (aref point 0) (aref x 0)) (- (aref point 1) (aref x 1)) (- (aref point 2) (aref x 2))))
      (%vec 0.0 0.0 0.0)))

(defun %friction (sa sb)
  (let ((fa (max 0.0 (f (shape-friction sa)))) (fb (max 0.0 (f (shape-friction sb)))))
    (declare (type single-float fa fb))
    (sqrt (* fa fb))))

(defun %inverse-or-0 (k) (if (> k 1e-12) (/ 1.0 k) 0.0))

(defun %make-constraint (sa sb point n depth dt cache)
  (let* ((a (shape-body sa)) (b (shape-body sb))
         (ra (%offset point a)) (rb (%offset point b)))
    (multiple-value-bind (t1 t2) (%tangents n)
      (let* ((c (%new-ct a b ra rb n t1 t2 point
                         (if a (bs-v a) +still+) (if a (bs-w a) +still+)
                         (if b (bs-v b) +still+) (if b (bs-w b) +still+)))
             (j (ct-j c)) (s (ct-s c)))
        (declare (type vec j s))
        (setf (aref s 0) (f (%inverse-or-0 (+ (%row j 0 a ra n 0) (%row j 0 b rb n 1))))
              (aref s 1) (f (%inverse-or-0 (+ (%row j +row+ a ra t1 0) (%row j +row+ b rb t1 1))))
              (aref s 2) (f (%inverse-or-0 (+ (%row j (* 2 +row+) a ra t2 0) (%row j (* 2 +row+) b rb t2 1)))))
        (setf (aref s 7) (%friction sa sb)
              (aref s 8) (if (%dynamic-p a) (f (bs-invm a)) 0.0)
              (aref s 9) (if (%dynamic-p b) (f (bs-invm b)) 0.0))
        (let* ((vn (%ct-vn c))
               (e (max (shape-bounce sa) (shape-bounce sb)))
               (rest (if (< vn -0.5) (* e (- vn)) 0.0)))
          (setf (aref s 3) (f (max rest (* (/ *baumgarte* dt) (max 0.0 (- depth *slop*)))))))
        ;; warm start from last step's impulse at (nearly) the same place
        (let ((old (find-if (lambda (o) (< (vdistance-sq (first o) point) 0.0025)) cache)))
          (when old
            (setf (aref s 4) (f (second old)) (aref s 5) (f (third old)) (aref s 6) (f (fourth old)))
            (%warm-start c)))
        c))))

(defun %ct-vn (c)
  "The bodies' relative velocity along C's normal."
  (declare (type ct c))
  (let ((j (ct-j c)) (va (ct-va c)) (wa (ct-wa c)) (vb (ct-vb c)) (wb (ct-wb c)))
    (declare (type vec j va wa vb wb))
    (%row-dv j 0 va wa vb wb)))

(defun %warm-start (c)
  (declare (type ct c))
  (let ((j (ct-j c)) (s (ct-s c)) (va (ct-va c)) (wa (ct-wa c)) (vb (ct-vb c)) (wb (ct-wb c)))
    (declare (type vec j s va wa vb wb))
    (let ((ima (aref s 8)) (imb (aref s 9)) (jn (aref s 4)) (jt1 (aref s 5)) (jt2 (aref s 6)))
      (declare (type single-float ima imb jn jt1 jt2))
      (%row-apply j 0 va wa vb wb ima imb jn)
      (%row-apply j 15 va wa vb wb ima imb jt1)
      (%row-apply j 30 va wa vb wb ima imb jt2))))

(defun %solve (c)
  "One pass of sequential impulses over the contact C: friction (bounded by the normal impulse so far), then the
   normal (never pulling).  One call-free float scope, so Modus keeps every number in it unboxed."
  (declare (type ct c))
  (let ((j (ct-j c)) (s (ct-s c)) (va (ct-va c)) (wa (ct-wa c)) (vb (ct-vb c)) (wb (ct-wb c)))
    (declare (type vec j s va wa vb wb))
    (let ((lim (* (aref s 7) (aref s 4))) (ima (aref s 8)) (imb (aref s 9)))
      (declare (type single-float lim ima imb))
      (macrolet ((tangent (o k acc)
                   `(let* ((old (aref s ,acc))
                           (new (max (- lim) (min lim (- old (* (%row-dv j ,o va wa vb wb) (aref s ,k))))))
                           (d (- new old)))
                      (declare (type single-float old new d))
                      (setf (aref s ,acc) new)
                      (%row-apply j ,o va wa vb wb ima imb d))))
        (tangent 15 1 5)
        (tangent 30 2 6))
      (let* ((old (aref s 4))
             (new (max 0.0 (+ old (* (- (aref s 3) (%row-dv j 0 va wa vb wb)) (aref s 0)))))
             (d (- new old)))
        (declare (type single-float old new d))
        (setf (aref s 4) new)
        (%row-apply j 0 va wa vb wb ima imb d)))))

;;; ---- the step ----------------------------------------------------------------------------------------------------

(defstruct (pair (:constructor %make-pair)) a b trigger contacts constraints relv)

(defun %pair-wanted-p (w a b)
  (let ((ba (shape-body a)) (bb (shape-body b)))
    (and (not (eq (shape-collider a) (shape-collider b)))
         (not (and (shape-rb a) (eq (shape-rb a) (shape-rb b))))
         (logbitp (shape-layer b) (aref (pw-masks w) (shape-layer a)))
         (if (or (shape-trigger a) (shape-trigger b))
             (or ba bb (typep (shape-collider a) 'character-controller) (typep (shape-collider b) 'character-controller))
             (or (%dynamic-p ba) (%dynamic-p bb))))))

(defun %overlap-xyz-p (a b)
  (and (<= (vx (shape-lo a)) (vx (shape-hi b))) (<= (vx (shape-lo b)) (vx (shape-hi a)))
       (<= (vy (shape-lo a)) (vy (shape-hi b))) (<= (vy (shape-lo b)) (vy (shape-hi a)))
       (<= (vz (shape-lo a)) (vz (shape-hi b))) (<= (vz (shape-lo b)) (vz (shape-hi a)))))

(defun %candidate-pairs (shapes)
  "Pairs whose bounds overlap: sort and sweep along x, and every plane against everything else."
  (let* ((planes (remove :plane shapes :key #'shape-kind :test-not #'eq))
         (solids (sort (remove :plane shapes :key #'shape-kind) #'< :key (lambda (s) (vx (shape-lo s)))))
         (out '()))
    (loop for (a . rest) on solids
          do (loop for b in rest
                   while (<= (vx (shape-lo b)) (vx (shape-hi a)))
                   do (when (%overlap-xyz-p a b) (push (cons a b) out))))
    (dolist (p planes) (dolist (s solids) (push (cons s p) out)))
    out))

(defvar *listeners* (cons -1 nil)
  "(epoch . alist of class -> the collision functions its instances answer beyond the default),
   redone when the scene's structure changes -- as UPDATE's callers are chosen when a component is added.")

(defun %listens-p (c fn)
  (unless (eql (car *listeners*) *structure-epoch*)
    (setf *listeners* (cons *structure-epoch* nil)))
  (let* ((class (class-of c)) (e (assoc class (cdr *listeners*) :test #'eq)))
    (unless e
      ;; asked with a stand-in COLLISION: a method may specialize the second argument no further than that
      (setf e (cons class (loop with proto = (%make-collision)
                                for g in (list #'on-collision-enter #'on-collision-stay #'on-collision-exit)
                                when (> (length (compute-applicable-methods g (list c proto))) 1) collect g)))
      (push e (cdr *listeners*)))
    (member fn (cdr e) :test #'eq)))

(defun %listeners (go fn &optional all)
  "GO's live components that answer FN themselves, or ALL its live ones (a trigger's: its methods may specialize
   on the other collider's class).  A fresh list: a callback may change GO's components."
  (when (and go (not (destroyed-p go)))
    (loop for c in (components go)
          when (and (or all (%listens-p c fn)) (not (typep c 'transform)) (%live-p c)) collect c)))

(defun %targets (shape)
  (let* ((go (game-object-of (shape-collider shape))) (rb (shape-rb shape)) (bgo (and rb (game-object-of rb))))
    (if (and bgo (not (eq bgo go))) (list go bgo) (list go))))

(defun %collision-for (pair this-a)
  "The COLLISION one side of PAIR is told of: the other side's things, normals toward this side."
  (let* ((me (if this-a (pair-a pair) (pair-b pair))) (other (if this-a (pair-b pair) (pair-a pair)))
         (sign (if this-a -1.0 1.0))
         (imp (vec3)))
    (declare (ignore me))
    (dolist (c (pair-constraints pair)) (v+! imp (v* (ct-n c) (* sign (ct-jn c)))))
    (%make-collision :collider (shape-collider other) :rigidbody (shape-rb other)
                     :game-object (game-object-of (shape-collider other))
                     :contacts (mapcar (lambda (c) (%make-contact-point (first c) (v* (second c) sign) (- (third c))))
                                       (pair-contacts pair))
                     :relative-velocity (if this-a (vneg (pair-relv pair)) (vcopy (pair-relv pair)))
                     :impulse imp)))

(defun %callbacks (pair phase)
  "Tell PAIR's two sides of PHASE; a side's COLLISION is made only if something there listens."
  (flet ((tell (targets fn arg-fn &optional all)
           (let ((arg nil) (made nil))
             (dolist (go targets)
               (dolist (c (%listeners go fn all))
                 (unless made (setf arg (funcall arg-fn) made t))
                 (when (%live-p c) (funcall fn c arg)))))))
    (if (pair-trigger pair)
        (let ((fn (ecase phase (:enter #'on-trigger-enter) (:stay #'on-trigger-stay) (:exit #'on-trigger-exit))))
          (tell (%targets (pair-a pair)) fn (lambda () (shape-collider (pair-b pair))) t)
          (tell (%targets (pair-b pair)) fn (lambda () (shape-collider (pair-a pair))) t))
        (let ((fn (ecase phase (:enter #'on-collision-enter) (:stay #'on-collision-stay) (:exit #'on-collision-exit))))
          (tell (%targets (pair-a pair)) fn (lambda () (%collision-for pair t)))
          (tell (%targets (pair-b pair)) fn (lambda () (%collision-for pair nil)))))))

(defun %spring-force (j)
  (let* ((rb (get-component j 'rigidbody)) (other (spring-joint-connected-body j))
         (pa (transform-point rb (spring-joint-anchor j)))
         (pb (if other (transform-point other (spring-joint-connected-anchor j)) (spring-joint-connected-anchor j)))
         (d (v- pb pa)) (len (vlength d)))
    (unless (spring-joint-rest-length j) (setf (spring-joint-rest-length j) len))
    (when (and rb (> len 1e-6))
      (let* ((dir (v/ d len))
             (fmag (+ (* (spring-joint-spring j) (- len (spring-joint-rest-length j)))
                      (* (spring-joint-damper j)
                         (vdot (v- (if other (point-velocity other pb) (vec3)) (point-velocity rb pa)) dir)))))
        (add-force-at-position rb (v* dir fmag) pa)
        (when other (add-force-at-position other (v* dir (- fmag)) pb))))))

(defun physics-step (scene dt)
  "One fixed step of SCENE's physics (*FIXED-STEP-HOOKS* calls it)."
  (let ((w (scene-physics scene)) (dt (f dt)))
    (when (and w (> dt 0))
      (let ((*scene* scene) (states (make-hash-table :test 'eq)) (pairs (make-hash-table :test 'equal))
            (cache (make-hash-table :test 'equal)) (constraints '()))
        (dolist (j (pw-joints w)) (when (%live-p j) (%spring-force j)))
        (dolist (rb (pw-bodies w)) (when (%live-p rb) (setf (gethash rb states) (%prepare-body rb w dt))))
        ;; contacts
        (let ((shapes (loop for c in (pw-colliders w) when (%live-p c) collect (%build-shape c states))))
          (dolist (ab (%candidate-pairs shapes))
            (let ((a (car ab)) (b (cdr ab)))
              (when (> (%collider-id (shape-collider a)) (%collider-id (shape-collider b))) (rotatef a b))
              (when (%pair-wanted-p w a b)
                (let ((contacts (collide a b)))
                  (when contacts
                    (let* ((key (cons (%collider-id (shape-collider a)) (%collider-id (shape-collider b))))
                           (trig (or (shape-trigger a) (shape-trigger b)))
                           (pair (%make-pair :a a :b b :trigger trig :contacts contacts
                                             :relv (v- (if (shape-body b) (bs-v (shape-body b)) (vec3))
                                                       (if (shape-body a) (bs-v (shape-body a)) (vec3))))))
                      (setf (gethash key pairs) pair)
                      (unless trig
                        (let ((old (gethash key (pw-cache w))))
                          (dolist (c contacts)
                            (let ((ct (%make-constraint a b (first c) (second c) (third c) dt old)))
                              (push ct (pair-constraints pair))
                              (push ct constraints))))))))))))
        ;; impulses
        (setf constraints (nreverse constraints))
        (dotimes (i (pw-iterations w)) (dolist (c constraints) (%solve c)))
        (maphash (lambda (key pair)
                   (setf (gethash key cache)
                         (mapcar (lambda (c) (list (ct-point c) (ct-jn c) (ct-jt1 c) (ct-jt2 c))) (pair-constraints pair))))
                 pairs)
        (setf (pw-cache w) cache)
        ;; move the bodies and write them back
        (maphash (lambda (rb bs)
                   (unless (bs-kinematic bs)
                     (let ((v (%freeze (bs-v bs) (rigidbody-freeze-position rb)))
                           (av (%freeze (bs-w bs) (rigidbody-freeze-rotation rb)))
                           (q (bs-q bs)))
                       (setf (rigidbody-velocity rb) (vcopy v) (rigidbody-angular-velocity rb) (vcopy av))
                       (setf (world-position rb) (v+ (bs-x bs) (v* v dt)))
                       (setf (world-rotation rb)
                             (%quat-normalize (v+ q (v* (quat* (quat (vx av) (vy av) (vz av) 0) q) (* 0.5 dt))))))))
                 states)
        ;; tell who touches whom
        (let ((prev (pw-pairs w)))
          (setf (pw-pairs w) pairs)
          (maphash (lambda (key pair) (%callbacks pair (if (gethash key prev) :stay :enter))) pairs)
          (maphash (lambda (key pair) (unless (gethash key pairs) (%callbacks pair :exit))) prev))))))

(pushnew 'physics-step *fixed-step-hooks*)

;;; ---- forces ------------------------------------------------------------------------------------------------------

(defun %rb-iapply (rb v) (%iapply (quat-normalize (world-rotation rb)) (%inv-moments rb) v))

(defun add-force (rb force &optional (mode :force))
  "Push RB: :FORCE (newtons, over the next step), :ACCELERATION (ignoring mass), :IMPULSE (at once), or
   :VELOCITY-CHANGE (at once, ignoring mass)."
  (ecase mode
    (:force (v+! (%rb-force rb) force))
    (:acceleration (v+! (%rb-force rb) (v* force (rigidbody-mass rb))))
    (:impulse (setf (rigidbody-velocity rb) (v+ (rigidbody-velocity rb) (v/ force (max 1e-6 (rigidbody-mass rb))))))
    (:velocity-change (setf (rigidbody-velocity rb) (v+ (rigidbody-velocity rb) force))))
  rb)

(defun add-relative-force (rb force &optional (mode :force))
  "ADD-FORCE with FORCE in RB's own axes."
  (add-force rb (transform-direction rb force) mode))

(defun add-torque (rb torque &optional (mode :force))
  "Turn RB: modes as ADD-FORCE's (:ACCELERATION and :VELOCITY-CHANGE ignore the inertia)."
  (ecase mode
    (:force (v+! (%rb-torque rb) torque))
    (:acceleration (setf (rigidbody-angular-velocity rb) (v+ (rigidbody-angular-velocity rb) (v* torque (fixed-delta-time)))))
    (:impulse (setf (rigidbody-angular-velocity rb) (v+ (rigidbody-angular-velocity rb) (%rb-iapply rb torque))))
    (:velocity-change (setf (rigidbody-angular-velocity rb) (v+ (rigidbody-angular-velocity rb) torque))))
  rb)

(defun add-force-at-position (rb force point &optional (mode :force))
  "FORCE at the world POINT: a push and a turn."
  (add-force rb force mode)
  (let ((tq (vcross (v- point (world-position rb)) force)))
    (case mode
      ((:force :impulse) (add-torque rb tq mode))
      (t (add-torque rb (%rb-iapply rb tq) :velocity-change))))
  rb)

(defun add-explosion-force (rb force center radius &optional (upwards 0.0) (mode :force))
  "Push RB away from CENTER, FORCE falling to nothing at RADIUS (no fall-off with RADIUS 0); UPWARDS lowers the
   centre, so things are thrown up as well as out."
  (let* ((c (v- center (vec3 0 upwards 0))) (d (v- (world-position rb) c)) (dist (vlength d)))
    (when (or (<= radius 0) (< dist radius))
      (add-force rb (v* (if (> dist 1e-6) (v/ d dist) (vec3 0 1 0)) (* force (if (> radius 0) (- 1 (/ dist radius)) 1)))
                 mode)))
  rb)

(defun point-velocity (rb point)
  "How fast the world POINT, carried by RB, is moving."
  (v+ (rigidbody-velocity rb) (vcross (rigidbody-angular-velocity rb) (v- point (world-position rb)))))

(defun move-position (rb p)
  "Put RB at P: a kinematic body moving so pushes what it meets."
  (setf (world-position rb) p))

(defun move-rotation (rb q) (setf (world-rotation rb) q))

;;; ---- queries -----------------------------------------------------------------------------------------------------

(defun %query-shapes (scene layer-mask query-triggers &optional exclude)
  (let ((w (scene-physics scene)))
    (and w (loop for c in (pw-colliders w)
                 when (and (%live-p c) (logbitp (layer (game-object-of c)) layer-mask)
                           (or query-triggers (not (collider-is-trigger c)))
                           (not (and exclude (funcall exclude c))))
                   collect (%build-shape c)))))

(defun %ray-sphere-out (o d c r)
  "Where the ray enters the sphere, NIL if it misses or starts inside."
  (let* ((m (v- o c)) (b (vdot m d)) (cc (- (vdot m m) (* r r))))
    (unless (or (<= cc 0) (> b 0))
      (let ((disc (- (* b b) cc))) (and (>= disc 0) (- (- b) (sqrt disc)))))))

(defun %ray-shape (s o d)
  "(values distance normal) where the ray O D enters S, or NIL."
  (ecase (shape-kind s)
    (:sphere (let ((tt (%ray-sphere-out o d (shape-center s) (shape-radius s))))
               (when tt (values tt (vnormalize (v- (v+ o (v* d tt)) (shape-center s)))))))
    (:box (let* ((lo (%box-local s o)) (ax (shape-axes s))
                 (ld (vec3 (vdot d (first ax)) (vdot d (second ax)) (vdot d (third ax))))
                 (h (shape-half s))
                 (tt (ray-aabb (%make-ray lo ld) (%make-aabb (vneg h) h))))
            (when (and tt (> tt 0))
              (let* ((p (v+ lo (v* ld tt)))
                     (i (let ((bi 0) (bv -1.0))
                          (dotimes (k 3 bi) (let ((r (/ (abs (aref p k)) (max 1e-9 (aref h k))))) (when (> r bv) (setf bv r bi k)))))))
                (values tt (v* (nth i ax) (if (minusp (aref p i)) -1.0 1.0)))))))
    (:plane (let* ((n (shape-normal s)) (den (vdot n d)))
              (when (< den -1e-9)
                (let ((tt (/ (- (+ (vdot n o) (shape-d s))) den))) (when (>= tt 0) (values tt (vcopy n)))))))
    (:capsule
     (let ((a (shape-a s)) (b (shape-b s)) (r (shape-radius s)) (best nil) (bn nil))
       (flet ((try (tt n) (when (and tt (or (null best) (< tt best))) (setf best tt bn n))))
         (let* ((ab (v- b a)) (len (vlength ab)))
           (when (> len 1e-6)
             (let* ((u (v/ ab len)) (ao (v- o a))
                    (op (v- ao (v* u (vdot ao u)))) (dp (v- d (v* u (vdot d u))))
                    (qa (vdot dp dp)) (qb (* 2 (vdot op dp))) (qc (- (vdot op op) (* r r))))
               (when (and (> qa 1e-12) (> qc 0))
                 (let ((disc (- (* qb qb) (* 4 qa qc))))
                   (when (>= disc 0)
                     (let ((tt (/ (- (- qb) (sqrt disc)) (* 2 qa))))
                       (when (> tt 0)
                         (let* ((p (v+ o (v* d tt))) (hh (vdot (v- p a) u)))
                           (when (<= 0 hh len) (try tt (vnormalize (v- (v- p a) (v* u hh))))))))))))))
         (dolist (c (list a b))
           (let ((tt (%ray-sphere-out o d c r))) (when tt (try tt (vnormalize (v- (v+ o (v* d tt)) c)))))))
       (when best (values best bn))))))

(defun raycast-all (origin direction &key (max-distance most-positive-single-float) (layer-mask +everything+)
                                        query-triggers (scene *scene*))
  "Every collider the ray from ORIGIN along DIRECTION enters within MAX-DISTANCE, nearest first, as RAYCAST-HITs.
   Colliders the ray starts inside are not hit; triggers only with QUERY-TRIGGERS."
  (let ((d (vnormalize direction)) (hits '()))
    (dolist (s (%query-shapes scene layer-mask query-triggers))
      (multiple-value-bind (tt n) (%ray-shape s origin d)
        (when (and tt (<= tt max-distance))
          (push (%make-raycast-hit :point (v+ origin (v* d tt)) :normal n :distance (f tt) :collider (shape-collider s)
                                   :rigidbody (shape-rb s) :game-object (game-object-of (shape-collider s)))
                hits))))
    (sort hits #'< :key #'raycast-hit-distance)))

(defun raycast (origin direction &rest keys &key max-distance layer-mask query-triggers scene)
  "The nearest RAYCAST-HIT along the ray, or NIL (see RAYCAST-ALL)."
  (declare (ignore max-distance layer-mask query-triggers scene))
  (first (apply #'raycast-all origin direction keys)))

(defun %overlapping (probe layer-mask query-triggers scene)
  (loop for s in (%query-shapes scene layer-mask query-triggers)
        when (and (or (eq (shape-kind s) :plane) (%overlap-xyz-p probe s)) (collide probe s))
          collect (shape-collider s)))

(defun overlap-sphere (center radius &key (layer-mask +everything+) query-triggers (scene *scene*))
  "The colliders touching the sphere."
  (%overlapping (%sphere-shape (%make-shape) (vcopy center) (f radius)) layer-mask query-triggers scene))

(defun overlap-box (center half-extents &key (rotation (quat-identity)) (layer-mask +everything+) query-triggers
                                          (scene *scene*))
  "The colliders touching the box of HALF-EXTENTS at CENTER, turned by ROTATION."
  (%overlapping (%box-shape (%make-shape) (vcopy center)
                            (list (quat-rotate rotation (vec3 1 0 0)) (quat-rotate rotation (vec3 0 1 0))
                                  (quat-rotate rotation (vec3 0 0 1)))
                            (vcopy half-extents))
                layer-mask query-triggers scene))

(defun check-sphere (center radius &rest keys)
  "Whether anything touches the sphere."
  (and (apply #'overlap-sphere center radius keys) t))

;;; ---- the character controller ------------------------------------------------------------------------------------

(defun %cc-shape (cc pos)
  (let* ((sc (lossy-scale cc))
         (r (* (capsule-collider-radius cc) (max (abs (vx sc)) (abs (vz sc)))))
         (half (max 0.0 (- (* 0.5 (capsule-collider-height cc) (abs (vy sc))) r))))
    (%capsule-shape (%make-shape :collider cc) pos (vec3 0 1 0) half r)))

(defun %cc-resolve (cc pos others)
  "POS pushed out of OTHERS: (values pos flags grounded).  Walkable ground pushes straight up, so standing on a
   slope does not slide."
  (let ((cos-limit (cos (character-controller-slope-limit cc))) (flags '()) (grounded nil))
    (dotimes (iter 4)
      (let ((me (%cc-shape cc pos)) (moved nil))
        (dolist (o others)
          (when (or (eq (shape-kind o) :plane) (%overlap-xyz-p me o))
            (let ((cs (collide me o)))
              (when cs
                (let* ((deep (reduce (lambda (x y) (if (> (third x) (third y)) x y)) cs))
                       (s (vneg (second deep))) (depth (third deep)))
                  (cond ((or (> (vy s) cos-limit)
                             ;; a lip no higher than STEP-OFFSET above the feet is climbed, not walked into
                             (and (> (vy s) 0.05)
                                  (<= (- (vy (first deep)) (- (vy (shape-a me)) (shape-radius me)))
                                      (character-controller-step-offset cc))))
                         (pushnew :below flags) (setf grounded t)
                         (when (> depth 1e-5)
                           (setf pos (v+ pos (vec3 0 (min (/ depth (vy s)) (character-controller-step-offset cc)) 0))
                                 moved t)))
                        ((< (vy s) -0.7)
                         (pushnew :above flags)
                         (when (> depth 1e-5) (setf pos (v+ pos (v* s depth)) moved t)))
                        (t (pushnew :sides flags)
                           (when (> depth 1e-5) (setf pos (v+ pos (v* s depth)) moved t))))
                  (when moved (setf me (%cc-shape cc pos))))))))
        (unless moved (return))))
    (values pos flags grounded)))

(defun %cc-sweep (cc start motion others)
  "START moved by MOTION in steps no longer than half the radius, pushed out after each."
  (let* ((r (max 0.05 (capsule-collider-radius cc)))
         (n (max 1 (ceiling (vlength motion) (* 0.5 r))))
         (step (v/ motion n)) (pos start) (flags '()) (grounded nil))
    (dotimes (i n)
      (multiple-value-bind (p fl g) (%cc-resolve cc (v+ pos step) others)
        (setf pos p flags (union flags fl) grounded (or grounded g))))
    (values pos flags grounded)))

(defun move (cc motion)
  "Move the character controller CC by MOTION (world units, this frame's), sliding along what it meets and climbing
   steps up to STEP-OFFSET; returns its collision flags, a list of :BELOW :SIDES :ABOVE."
  (let* ((go (game-object-of cc)) (scene (or (scene-of go) *scene*))
         (mine (cons go (descendants go)))
         (masks (and (scene-physics scene) (pw-masks (scene-physics scene))))
         (others (remove-if (lambda (s) (and masks (not (logbitp (shape-layer s) (aref masks (layer go))))))
                            (%query-shapes scene +everything+ nil
                                           (lambda (c) (member (game-object-of c) mine)))))
         (start (transform-point go (collider-center cc))))
    (multiple-value-bind (pos flags grounded) (%cc-sweep cc start motion others)
      ;; A STEP: blocked at the sides while walking, try going up, across, and down again
      (when (and (member :sides flags) (<= (vy motion) 1e-6) (> (character-controller-step-offset cc) 0))
        (let ((up (vec3 0 (character-controller-step-offset cc) 0))
              (flat (vec3 (vx motion) 0 (vz motion))))
          (multiple-value-bind (p1) (%cc-sweep cc start up others)
            (multiple-value-bind (p2 f2) (%cc-sweep cc p1 flat others)
              (multiple-value-bind (p3 f3 g3) (%cc-sweep cc p2 (v- (vec3 0 (min 0.0 (vy motion)) 0) up) others)
                (flet ((progress (p) (vlength (vec3 (- (vx p) (vx start)) 0 (- (vz p) (vz start))))))
                  (when (and g3 (> (progress p3) (+ (progress pos) 1e-3)))
                    (setf pos p3 flags (union f2 f3) grounded t))))))))
      ;; standing still on the ground is still grounded: a short probe below
      (unless grounded
        (multiple-value-bind (p fl g)
            (%cc-resolve cc (v- pos (vec3 0 (* 2 (max 0.001 (character-controller-skin-width cc))) 0)) others)
          (declare (ignore p))
          (when g (setf grounded t flags (union flags (intersection fl '(:below)))))))
      (let ((d (v- pos start)) (dt (delta-time)))
        (setf (world-position go) (v+ (world-position go) d))
        (setf (character-controller-velocity cc) (if (> dt 0) (v/ d dt) (vec3))
              (character-controller-collision-flags cc) flags
              (character-controller-grounded cc) grounded))
      flags)))
