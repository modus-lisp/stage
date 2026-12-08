;;;; particles.lisp -- particle systems: sparks, smoke, rain, fire, drawn as quads that face the camera.
;;;;
;;;;   (add-component torch 'particle-system :rate 40 :lifetime '(0.6 1.0) :speed '(1.0 2.0) :size 0.3
;;;;                  :shape '(:cone 20 0.1) :gravity -0.2
;;;;                  :colors (list (list 0 (vec4 1 0.8 0.3 1)) (list 1 (vec4 1 0.2 0 0)))
;;;;                  :sizes '((0 1.0) (1 0.2)))
;;;;   (emit (get-component torch 'particle-system) 50)        a burst
;;;;
;;;; Each particle lives LIFETIME seconds, starts at SPEED out of the SHAPE, falls with GRAVITY, and takes its colour
;;;; and size along the COLORS and SIZES ramps over its life.  Simulated each frame in the world's space (or the
;;;; object's: SPACE :LOCAL), drawn with the :PARTICLE shader: unlit, its colour per vertex.  A vertex has no room
;;;; for a colour, so a particle's rides in the normal (r g b) and its alpha in u: u + 2 * round(alpha * 255), which
;;;; the shader (and the rasterizer) take apart again.

(in-package #:stage)

(defexport particle-system particle-system-rate particle-system-lifetime particle-system-speed particle-system-size
  particle-system-shape particle-system-gravity particle-system-colors particle-system-sizes particle-system-max
  particle-system-looping particle-system-duration particle-system-bursts particle-system-space
  particle-system-material particle-system-play-on-awake particle-system-velocity particle-system-drag
  particle-system-additive
  emit play-particles stop-particles clear-particles particle-count particles-playing-p particle-material)

(defun particle-material (&key texture additive (color '(1 1 1 1)))
  "A material for particles: unlit, see-through, both faces, depth tested but not written."
  (make-material :shader :particle :transparent t :cull :none :depth :test :color color :texture texture
                 :blend (if additive :additive :alpha) :name "particle"))

(defcomponent particle-system (renderer)
  ((rate 10.0 :documentation "Particles a second while playing.")
   (bursts '() :documentation "(time count) pairs: COUNT at once, TIME seconds into each cycle.")
   (duration 5.0 :documentation "A cycle's length.")
   (looping t)
   (play-on-awake t)
   (lifetime 2.0 :documentation "Seconds a particle lives: a number, or (min max).")
   (speed 2.0 :documentation "Its starting speed: a number or (min max).")
   (size 0.2 :documentation "Its size: a number or (min max).")
   (velocity nil :documentation "A vec3 added to each particle's velocity, as Velocity over Lifetime.")
   (drag 0.0 :documentation "How much of its speed it loses a second.")
   (shape '(:cone 25 0.0) :documentation "(:cone degrees radius) along its up, (:sphere radius), (:box x y z), (:point).")
   (gravity 0.0 :documentation "Times the physics' gravity, 9.81 down.")
   (colors (list (list 0 (vec4 1 1 1 1)) (list 1 (vec4 1 1 1 0))) :documentation "(u rgba) ramp over life.")
   (sizes '((0 1.0) (1 1.0)) :documentation "(u scale) ramp over life.")
   (space :world :documentation ":WORLD (they stay where they were made) or :LOCAL (they move with the object).")
   (max 500)
   (material nil)
   (additive nil)
   ;; the running state
   (particles (make-array 0 :adjustable t :fill-pointer t) :transient t)
   (playing nil :transient t) (clock 0.0 :transient t) (owed 0.0 :transient t) (burst-index 0 :transient t)
   (mesh nil :transient t) (random (make-random-state t) :transient t)))

;; a particle: position, velocity, age, life, size, a seed for its own variation
(defstruct (particle (:constructor %make-particle (position velocity life size)))
  position velocity (age 0.0) life size)

(defun %pick (spec state)
  (if (consp spec)
      (let ((lo (f (first spec))) (hi (f (second spec)))) (+ lo (* (- hi lo) (random 1.0 state))))
      (f spec)))

(defun %ramp (ramp u)
  "RAMP ((u value) ...) at U, values numbers or vectors, linear between."
  (let ((prev (first ramp)))
    (dolist (k (rest ramp) (second prev))
      (when (<= u (first k))
        (let* ((u0 (first prev)) (u1 (first k)) (s (if (= u1 u0) 1.0 (/ (- u u0) (- u1 u0)))))
          (return (if (numberp (second k)) (lerpf (second prev) (second k) s) (vlerp (second prev) (second k) s)))))
      (setf prev k))))

(defmethod on-enable ((ps particle-system))
  (when (particle-system-play-on-awake ps) (play-particles ps)))

(defmethod after-copy ((ps particle-system) original)
  (declare (ignore original))
  (setf (particle-system-particles ps) (make-array 0 :adjustable t :fill-pointer t)
        (particle-system-mesh ps) nil (particle-system-random ps) (make-random-state t)))

(defun play-particles (ps)
  (setf (particle-system-playing ps) t (particle-system-clock ps) 0.0 (particle-system-burst-index ps) 0) ps)
(defun stop-particles (ps) "Stop making new ones; those alive live out their lives." (setf (particle-system-playing ps) nil) ps)
(defun clear-particles (ps) (setf (fill-pointer (particle-system-particles ps)) 0) ps)
(defun particle-count (ps) (fill-pointer (particle-system-particles ps)))
(defun particles-playing-p (ps) (or (particle-system-playing ps) (plusp (particle-count ps))))

(defun %spawn-direction (ps)
  "(values offset direction) out of the shape, in the object's space, +Y its up."
  (let ((st (particle-system-random ps)) (shape (particle-system-shape ps)))
    (flet ((rnd () (- (random 2.0 st) 1.0)))
      (ecase (first shape)
        (:cone (destructuring-bind (&optional (degrees 25) (radius 0.0)) (rest shape)
                 (let* ((a (* (random 1.0 st) 2 pi)) (spread (* (rad degrees) (sqrt (random 1.0 st))))
                        (dir (vec3 (* (sin spread) (cos a)) (cos spread) (* (sin spread) (sin a))))
                        (r (* radius (sqrt (random 1.0 st)))))
                   (values (vec3 (* r (cos a)) 0 (* r (sin a))) dir))))
        (:sphere (let ((d (vnormalize (vec3 (rnd) (rnd) (rnd)))))
                   (values (v* d (* (or (second shape) 0.5) (random 1.0 st))) (if (< (vlength d) 0.5) (vec3 0 1 0) d))))
        (:box (destructuring-bind (&optional (x 1) (y 1) (z 1)) (rest shape)
                (values (vec3 (* 0.5 x (rnd)) (* 0.5 y (rnd)) (* 0.5 z (rnd))) (vec3 0 1 0))))
        (:point (values (vec3 0 0 0) (vnormalize (vec3 (rnd) (rnd) (rnd)))))))))

(defun emit (ps n)
  "N new particles now (no more than MAX alive)."
  (let ((st (particle-system-random ps)) (arr (particle-system-particles ps))
        (local (eq (particle-system-space ps) :local)))
    (dotimes (i (min n (- (particle-system-max ps) (fill-pointer arr))))
      (multiple-value-bind (offset dir) (%spawn-direction ps)
        (let* ((speed (%pick (particle-system-speed ps) st))
               (pos (if local offset (transform-point ps offset)))
               (vel (v* (if local dir (transform-direction ps dir)) speed)))
          (vector-push-extend (%make-particle pos vel (%pick (particle-system-lifetime ps) st)
                                              (%pick (particle-system-size ps) st))
                              arr))))
    ps))

(defun %particle-move (v pos extra g drag dt)
  "Gravity G and DRAG on the velocity V, then POS moved by it (and EXTRA, the system's own velocity) over DT."
  (declare (type vec v pos) (type single-float g drag dt))
  (setf (aref v 1) (+ (aref v 1) (* g dt)))
  (when (> drag 0.0)
    (let ((k (max 0.0 (- 1.0 (* drag dt)))))
      (declare (type single-float k))
      (setf (aref v 0) (* k (aref v 0)) (aref v 1) (* k (aref v 1)) (aref v 2) (* k (aref v 2)))))
  (if extra
      (let ((e extra))
        (declare (type vec e))
        (dotimes (k 3) (setf (aref pos k) (+ (aref pos k) (* dt (+ (aref v k) (aref e k)))))))
      (dotimes (k 3) (setf (aref pos k) (+ (aref pos k) (* dt (aref v k))))))
  nil)

(defmethod update ((ps particle-system))
  (let* ((dt (delta-time)) (arr (particle-system-particles ps))
         (g (* -9.81 (particle-system-gravity ps))) (drag (particle-system-drag ps))
         (extra (particle-system-velocity ps)))
    ;; age, move, and drop the dead (the last one moved into its place)
    (let ((i 0))
      (loop while (< i (fill-pointer arr))
            do (let ((p (aref arr i)))
                 (incf (particle-age p) dt)
                 (if (>= (particle-age p) (particle-life p))
                     (progn (setf (aref arr i) (aref arr (1- (fill-pointer arr)))) (decf (fill-pointer arr)))
                     (progn (%particle-move (particle-velocity p) (particle-position p) extra (f g) (f drag) (f dt))
                            (incf i))))))
    ;; new ones: the rate's, and the bursts due this cycle
    (when (particle-system-playing ps)
      (let ((clock (+ (particle-system-clock ps) dt)) (dur (particle-system-duration ps)))
        (incf (particle-system-owed ps) (* dt (particle-system-rate ps)))
        (let ((whole (floor (particle-system-owed ps))))
          (when (plusp whole) (emit ps whole) (decf (particle-system-owed ps) whole)))
        (loop for b in (nthcdr (particle-system-burst-index ps) (particle-system-bursts ps))
              while (<= (first b) clock)
              do (emit ps (second b)) (incf (particle-system-burst-index ps)))
        (when (>= clock dur)
          (if (particle-system-looping ps)
              (setf clock (- clock dur) (particle-system-burst-index ps) 0)
              (setf (particle-system-playing ps) nil)))
        (setf (particle-system-clock ps) clock)))))

(defmethod renderer-bounds ((ps particle-system))
  (let ((arr (particle-system-particles ps)))
    (when (plusp (fill-pointer arr))
      (let ((lo (vcopy (particle-position (aref arr 0)))) (hi (vcopy (particle-position (aref arr 0)))) (big 0.0))
        (declare (type vec lo hi))
        (loop for p across arr
              do (let ((q (particle-position p)))
                   (declare (type vec q))
                   (dotimes (k 3)
                     (setf (aref lo k) (min (aref lo k) (aref q k)) (aref hi k) (max (aref hi k) (aref q k)))))
                 (setf big (max big (particle-size p))))
        (let ((b (aabb-expand (make-aabb lo hi) big)))
          (if (eq (particle-system-space ps) :local) (aabb-transform b (world-matrix ps)) b))))))

(defun %particle-quad (verts o pos right up c s alpha255)
  "One particle's four corners into VERTS from O: POS +/- S along RIGHT and UP, colour C, its alpha (times 2, in the
   u coordinate's integer part) ALPHA255."
  (declare (type vec verts pos right up c) (type fixnum o) (type single-float s alpha255))
  (macrolet ((corner (k sx sy tu tv)
               `(let ((o (+ o (* ,k +vertex-floats+))))
                  (declare (type fixnum o))
                  (setf (aref verts o) (+ (aref pos 0) (* ,sx s (aref right 0)) (* ,sy s (aref up 0)))
                        (aref verts (+ o 1)) (+ (aref pos 1) (* ,sx s (aref right 1)) (* ,sy s (aref up 1)))
                        (aref verts (+ o 2)) (+ (aref pos 2) (* ,sx s (aref right 2)) (* ,sy s (aref up 2)))
                        (aref verts (+ o 3)) (aref c 0) (aref verts (+ o 4)) (aref c 1) (aref verts (+ o 5)) (aref c 2)
                        (aref verts (+ o 6)) (+ ,tu alpha255) (aref verts (+ o 7)) ,tv))))
    (corner 0 -1.0 -1.0 0.0 1.0)
    (corner 1 1.0 -1.0 1.0 1.0)
    (corner 2 1.0 1.0 1.0 0.0)
    (corner 3 -1.0 1.0 0.0 0.0)
    nil))

(defun %sort-far-first (arr n eye)
  "ARR's first N particles in place, farthest from EYE first: an insertion sort, as good as linear on last frame's
   order, which is nearly this frame's (the update keeps the array's order but for the dead)."
  (declare (type vec eye) (type fixnum n))
  (let ((d (make-array n :element-type 'single-float)))
    (declare (type vec d))
    (dotimes (i n)
      (let ((q (particle-position (aref arr i))))
        (declare (type vec q))
        (let ((x (- (aref q 0) (aref eye 0))) (y (- (aref q 1) (aref eye 1))) (z (- (aref q 2) (aref eye 2))))
          (declare (type single-float x y z))
          (setf (aref d i) (+ (* x x) (* y y) (* z z))))))
    (loop for i from 1 below n
          do (let ((key (aref d i)) (p (aref arr i)) (j (1- i)))
               (declare (type single-float key) (type fixnum j))
               (loop while (and (>= j 0) (< (aref d j) key))
                     do (setf (aref d (1+ j)) (aref d j) (aref arr (1+ j)) (aref arr j))
                        (decf j))
               (setf (aref d (1+ j)) key (aref arr (1+ j)) p)))
    arr))

(defmethod %draw-custom (backend (ps particle-system) frame)
  "The live particles as quads facing the camera, built into one mesh and drawn."
  (let* ((arr (particle-system-particles ps)) (n (fill-pointer arr)))
    (when (plusp n)
      (let* ((view (frame-view frame))
             ;; the camera's right and up in the world: the view matrix's first two rows
             (right (vec3 (aref view 0) (aref view 4) (aref view 8)))
             (up (vec3 (aref view 1) (aref view 5) (aref view 9)))
             (mesh (or (particle-system-mesh ps)
                       (setf (particle-system-mesh ps) (make-mesh :vertices (vzero 0) :indices '() :name "particles"))))
             (verts (make-array (* n 4 +vertex-floats+) :element-type 'single-float))
             (indices (make-array (* n 6) :element-type '(unsigned-byte 32)))
             (local (eq (particle-system-space ps) :local))
             (colors (particle-system-colors ps)) (sizes (particle-system-sizes ps)))
        (when local
          ;; the camera's axes in the object's space, so the quads still face it
          (let ((inv (world-to-local ps)))
            (setf right (vnormalize (mat4-direction inv right)) up (vnormalize (mat4-direction inv up)))))
        ;; farthest first, so see-through ones lay over one another rightly
        (let ((eye (if local (inverse-transform-point ps (frame-eye frame)) (frame-eye frame))))
          (%sort-far-first arr n eye))
        (dotimes (i n)
          (let* ((p (aref arr i)) (u (/ (particle-age p) (particle-life p)))
                 (c (%ramp colors u)) (s (f (* 0.5 (particle-size p) (%ramp sizes u))))
                 (alpha255 (f (* 2 (round (* 255 (clampf (vw c) 0.0 1.0)))))))
            (%particle-quad verts (* i 4 +vertex-floats+) (particle-position p) right up c s alpha255)
            (loop for k in '(0 1 2 0 2 3) for j from 0 do (setf (aref indices (+ (* i 6) j)) (+ (* i 4) k)))))
        (setf (mesh-vertices mesh) verts (mesh-indices mesh) indices)
        (mesh-changed mesh)
        (backend-draw-mesh backend mesh
                           (or (particle-system-material ps)
                               (setf (particle-system-material ps)
                                     (particle-material :additive (particle-system-additive ps))))
                           (if local (world-matrix ps) (mat4-identity)))))))
