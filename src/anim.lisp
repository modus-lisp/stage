;;;; anim.lisp -- easing, tweens, animation curves and clips, and the ANIMATION component that plays them.
;;;;
;;;;   (tween-position cube (vec3 0 3 0) 1.5 :ease :out-bounce :on-complete (lambda () ...))
;;;;   (tween cube 2.0 (lambda (v) (setf (light-intensity l) v)) 0 4 :loops -1 :ping-pong t)
;;;;
;;;;   (make-curve '((0 0) (1 2) (2 0)))                       a smooth (Hermite, auto tangents) scalar curve
;;;;   (curve-evaluate curve 0.5)
;;;;
;;;;   (make-clip "wave" (list (make-track "Arm/Hand" :rotation (make-curve ... :kind :quaternion)))
;;;;              :wrap :loop :events (list (cons 0.5 (lambda (anim) ...))))
;;;;   (add-component robot 'animation :clips (list clip))      plays its first clip by itself
;;;;   (play-animation (get-component robot 'animation) "wave" :crossfade 0.3)
;;;;
;;;; A track is bound to a node by its path below the animated object ("" for the object itself) and a property:
;;;; :POSITION, :ROTATION, :SCALE (local), or (:FIELD component-class field) for any numeric or vector field.
;;;; Curves hold numbers or single-float vectors; quaternion curves (:KIND :QUATERNION) slerp between keys.

(in-package #:stage)

(defexport ease tween tween-position tween-local-position tween-scale tween-rotation tween-color
  animation-curve make-curve curve-evaluate curve-keys curve-interpolation curve-wrap curve-kind curve-start curve-end
  keyframe make-keyframe keyframe-time keyframe-value keyframe-in keyframe-out smooth-tangents
  animation-clip make-clip clip-name clip-length clip-wrap clip-tracks clip-events clip-sample
  track make-track track-path track-property track-curve
  animation animation-clips animation-play-automatically animation-default-clip
  play-animation crossfade-animation stop-animation animation-playing-p animation-time animation-normalized-time
  find-clip add-clip)

;;; ---- easing ------------------------------------------------------------------------------------------------------

(defun %bounce-out (u)
  (let ((n 7.5625) (d 2.75))
    (cond ((< u (/ 1 d)) (* n u u))
          ((< u (/ 2 d)) (let ((u (- u (/ 1.5 d)))) (+ (* n u u) 0.75)))
          ((< u (/ 2.5 d)) (let ((u (- u (/ 2.25 d)))) (+ (* n u u) 0.9375)))
          (t (let ((u (- u (/ 2.625 d)))) (+ (* n u u) 0.984375))))))

(defun %ease-in (family u)
  "The :IN form of FAMILY at U."
  (ecase family
    (:quad (* u u))
    (:cubic (* u u u))
    (:quart (* u u u u))
    (:quint (* u u u u u))
    (:sine (- 1 (cos (* u (/ pi 2)))))
    (:expo (if (zerop u) 0.0 (expt 2.0 (* 10 (- u 1)))))
    (:circ (- 1 (sqrt (max 0.0 (- 1 (* u u))))))
    (:back (let ((s 1.70158)) (* u u (- (* (+ s 1) u) s))))
    (:elastic (if (or (zerop u) (= u 1)) u
                  (- (* (expt 2.0 (* 10 (- u 1))) (sin (* (- (* 10 u) 10.75) (/ (* 2 pi) 3)))))))
    (:bounce (- 1 (%bounce-out (- 1 u))))))

(defun ease (kind u)
  "U (0..1) eased by KIND: :LINEAR, or :IN-, :OUT- or :IN-OUT- followed by QUAD CUBIC QUART QUINT SINE EXPO CIRC BACK
   ELASTIC BOUNCE (as :OUT-CUBIC); or KIND a function of U."
  (let ((u (f (clampf u 0.0 1.0))))
    (if (functionp kind)
        (f (funcall kind u))
        (let* ((name (symbol-name kind))
               (r (cond ((string= name "LINEAR") u)
                        ((and (> (length name) 7) (string= name "IN-OUT-" :end1 7))
                         (let ((fam (intern (subseq name 7) :keyword)))
                           (if (< u 0.5)
                               (/ (%ease-in fam (* 2 u)) 2)
                               (- 1 (/ (%ease-in fam (* 2 (- 1 u))) 2)))))
                        ((and (> (length name) 3) (string= name "IN-" :end1 3))
                         (%ease-in (intern (subseq name 3) :keyword) u))
                        ((and (> (length name) 4) (string= name "OUT-" :end1 4))
                         (- 1 (%ease-in (intern (subseq name 4) :keyword) (- 1 u))))
                        (t (error "no easing named ~S" kind)))))
          (f r)))))

;;; ---- interpolating values: numbers, vectors, quaternions ---------------------------------------------------------

(defun %lerp-value (a b u &optional rotation)
  (cond ((numberp a) (f (+ a (* (- b a) u))))
        (rotation (quat-slerp a b u))
        (t (vlerp a b u))))

;;; ---- tweens ------------------------------------------------------------------------------------------------------

(defun tween (owner seconds setter from to &key (ease :linear) (delay 0) on-complete (loops 1) ping-pong unscaled
                                              rotation)
  "Call SETTER each frame for SECONDS with a value going from FROM to TO (numbers, vectors, or quaternions with
   ROTATION true, slerped), eased by EASE, after DELAY; LOOPS times (-1 forever), back and forth if PING-PONG; then
   ON-COMPLETE.  FROM may be a function, called when the tween begins (where a thing is then).  Returns the routine
   handle (STOP-ROUTINE ends it)."
  (let* ((start nil) (forward t)
         (one (seq (call (lambda () (unless start (setf start (if (functionp from) (funcall from) from)))))
                   (during seconds (lambda (u)
                                     (let ((e (ease ease (if forward u (- 1 u)))))
                                       (funcall setter (%lerp-value start to e rotation)))))
                   (call (lambda () (when ping-pong (setf forward (not forward)))))))
         (body (if (and (integerp loops) (minusp loops)) (forever one) (repeat (max 1 loops) one))))
    (start-routine owner
                   (seq (wait delay)
                        body
                        (call (lambda () (when on-complete (funcall on-complete)))))
                   :unscaled unscaled)))

(defun tween-position (x to seconds &rest keys)
  "Move X (an object or component) to the world position TO."
  (apply #'tween x seconds (lambda (v) (setf (world-position x) v)) (lambda () (world-position x)) to keys))

(defun tween-local-position (x to seconds &rest keys)
  (apply #'tween x seconds (lambda (v) (setf (local-position x) v)) (lambda () (vcopy (local-position x))) to keys))

(defun tween-scale (x to seconds &rest keys)
  (let ((to (if (numberp to) (vec3 to to to) to)))
    (apply #'tween x seconds (lambda (v) (setf (local-scale x) v)) (lambda () (vcopy (local-scale x))) to keys)))

(defun tween-rotation (x to seconds &rest keys)
  "Turn X to the world rotation TO (a quaternion) along the shorter arc."
  (apply #'tween x seconds (lambda (q) (setf (world-rotation x) q)) (lambda () (world-rotation x)) to :rotation t keys))

(defun tween-color (material to seconds &rest keys &key (owner *scene*) &allow-other-keys)
  "Fade MATERIAL's colour to TO ((r g b [a]), #xRRGGBB, or a vec4); OWNER the routine's (the scene by default)."
  (let ((keys (copy-list keys)) (to (%color4 to)))
    (remf keys :owner)
    (apply #'tween owner seconds (lambda (c) (setf (material-color material) c) (material-changed material))
           (lambda () (vcopy (material-color material))) to keys)))

;;; ---- curves ------------------------------------------------------------------------------------------------------

(defstruct (keyframe (:constructor make-keyframe (time value &optional in out)))
  time value in out)

(defstruct (animation-curve (:conc-name curve-) (:constructor %make-curve))
  ;; INTERPOLATION :HERMITE (tangents), :LINEAR or :STEP; WRAP outside its keys :CLAMP (or :ONCE), :LOOP or
  ;; :PING-PONG; KIND :SCALAR, :VECTOR or :QUATERNION
  (keys #() :type simple-vector) (interpolation :hermite) (wrap :clamp) (kind :scalar))

(defun %val (x)
  (cond ((numberp x) (f x))
        ((typep x '(simple-array single-float (*))) x)
        (t (%floats x))))

(defun %zero-like (v) (if (numberp v) 0.0 (vzero (length v))))

(defun curve-start (c) (keyframe-time (aref (curve-keys c) 0)))
(defun curve-end (c) (let ((k (curve-keys c))) (keyframe-time (aref k (1- (length k))))))

(defun %v- (a b) (if (numberp a) (- a b) (v- a b)))
(defun %v* (a s) (if (numberp a) (* a s) (v* a s)))
(defun %v+ (a b) (if (numberp a) (+ a b) (v+ a b)))

(defun smooth-tangents (curve)
  "Every key's tangents set to the slope through its neighbours (one-sided at the ends): a smooth curve."
  (let* ((keys (curve-keys curve)) (n (length keys)))
    (dotimes (i n curve)
      (let* ((k (aref keys i))
             (a (aref keys (max 0 (1- i)))) (b (aref keys (min (1- n) (1+ i))))
             (dt (- (keyframe-time b) (keyframe-time a)))
             (slope (if (or (= n 1) (zerop dt))
                        (%zero-like (keyframe-value k))
                        (%v* (%v- (keyframe-value b) (keyframe-value a)) (/ 1.0 dt)))))
        (setf (keyframe-in k) slope (keyframe-out k) slope)))))

(defun make-curve (keys &key (interpolation :hermite) (wrap :clamp) kind)
  "A curve through KEYS: keyframes, or lists (time value [in-tangent out-tangent]); values numbers or vectors (lists
   are made single-float vectors).  Hermite keys with no tangents get smooth ones.  KIND defaults from the values:
   :SCALAR or :VECTOR (say :QUATERNION for rotations)."
  (let* ((ks (map 'vector (lambda (k)
                            (if (keyframe-p k)
                                k
                                (destructuring-bind (time value &optional in out) k
                                  (make-keyframe (f time) (%val value) (and in (%val in)) (and out (%val out))))))
                  keys))
         (ks (sort ks #'< :key #'keyframe-time))
         (c (%make-curve :keys ks :interpolation interpolation :wrap wrap
                         :kind (or kind (if (numberp (keyframe-value (aref ks 0))) :scalar :vector)))))
    (when (and (eq interpolation :hermite) (some (lambda (k) (null (keyframe-out k))) ks))
      (let ((given (map 'list (lambda (k) (cons (keyframe-in k) (keyframe-out k))) ks)))
        (smooth-tangents c)
        ;; keep tangents that were given
        (loop for k across ks for (in . out) in given
              do (when in (setf (keyframe-in k) in)) (when out (setf (keyframe-out k) out)))))
    c))

(defun %wrap-time (c time)
  (let* ((a (curve-start c)) (b (curve-end c)) (len (- b a)))
    (if (<= len 0)
        a
        (ecase (curve-wrap c)
          ((:clamp :once) (clampf time a b))
          (:loop (+ a (repeatf (- time a) len)))
          (:ping-pong (+ a (ping-pong (- time a) len)))))))

(defun %hermite (p0 m0 p1 m1 s dt)
  (let* ((s2 (* s s)) (s3 (* s2 s))
         (h00 (+ (* 2 s3) (* -3 s2) 1)) (h10 (+ s3 (* -2 s2) s))
         (h01 (+ (* -2 s3) (* 3 s2))) (h11 (- s3 s2)))
    (if (numberp p0)
        (f (+ (* h00 p0) (* h10 dt m0) (* h01 p1) (* h11 dt m1)))
        (v+ (v* p0 h00) (v* m0 (* h10 dt)) (v* p1 h01) (v* m1 (* h11 dt))))))

(defun curve-evaluate (c time)
  "C's value at TIME (wrapped by its wrap mode)."
  (let* ((keys (curve-keys c)) (n (length keys)) (time (%wrap-time c time)) (quat (eq (curve-kind c) :quaternion)))
    (cond ((= n 1) (keyframe-value (aref keys 0)))
          ((<= time (keyframe-time (aref keys 0))) (keyframe-value (aref keys 0)))
          ((>= time (keyframe-time (aref keys (1- n)))) (keyframe-value (aref keys (1- n))))
          (t
           ;; binary search for the key at or before TIME
           (let ((lo 0) (hi (1- n)))
             (loop while (> (- hi lo) 1)
                   do (let ((mid (floor (+ lo hi) 2)))
                        (if (<= (keyframe-time (aref keys mid)) time) (setf lo mid) (setf hi mid))))
             (let* ((k0 (aref keys lo)) (k1 (aref keys hi))
                    (dt (- (keyframe-time k1) (keyframe-time k0)))
                    (s (if (zerop dt) 0.0 (/ (- time (keyframe-time k0)) dt)))
                    (a (keyframe-value k0)) (b (keyframe-value k1)))
               (ecase (curve-interpolation c)
                 (:step a)
                 (:linear (%lerp-value a b s quat))
                 (:hermite
                  (let ((v (%hermite a (or (keyframe-out k0) (%zero-like a)) b (or (keyframe-in k1) (%zero-like b)) s dt)))
                    (if quat (quat-normalize v) v))))))))))

;;; ---- clips -------------------------------------------------------------------------------------------------------

(defstruct (track (:constructor make-track (path property curve)))
  (path "") property curve)

(defstruct (animation-clip (:conc-name clip-) (:constructor %make-clip))
  name (length 0.0) (wrap :once) (tracks '()) (events '()))

(defun make-clip (name tracks &key length (wrap :once) events)
  "A clip of TRACKS, LENGTH seconds (its curves' last key if not given); EVENTS a list of (time . function), each
   called with the ANIMATION component as play passes TIME."
  (%make-clip :name name :tracks tracks :wrap wrap :events (sort (copy-list events) #'< :key #'car)
              :length (f (or length (reduce #'max tracks :key (lambda (tr) (curve-end (track-curve tr)))
                                                          :initial-value 0.0)))))

(defun %clip-time (clip time)
  "TIME on CLIP's own clock wrapped by its wrap mode."
  (let ((len (clip-length clip)))
    (if (<= len 0) 0.0
        (ecase (clip-wrap clip)
          ((:once :clamp) (clampf time 0.0 len))
          (:loop (repeatf time len))
          (:ping-pong (ping-pong time len))))))

(defun clip-sample (clip time)
  "What CLIP says at TIME: a list of (path property value)."
  (let ((u (%clip-time clip time)))
    (mapcar (lambda (tr) (list (track-path tr) (track-property tr) (curve-evaluate (track-curve tr) u)))
            (clip-tracks clip))))

;;; ---- the animation component -------------------------------------------------------------------------------------

(defstruct (anim-state (:conc-name state-))
  clip (time 0.0) (speed 1.0) (weight 1.0) (target 1.0) (fade 0.0) (done nil))

(defcomponent animation ()
  ((clips '() :documentation "The clips it can play, ANIMATION-CLIPs.")
   (play-automatically t)
   (default-clip nil :documentation "The clip's name to play first; the first clip if NIL.")
   (states '() :transient t :accessor %animation-states))
  (:documentation "Unity's (legacy) Animation: plays clips on this object and those below it, crossfading."))

(defun find-clip (anim name)
  (if (animation-clip-p name) name (find name (animation-clips anim) :key #'clip-name :test #'equal)))

(defun add-clip (anim clip)
  (setf (animation-clips anim) (append (remove (clip-name clip) (animation-clips anim) :key #'clip-name :test #'equal)
                                       (list clip)))
  clip)

(defmethod start ((a animation))
  (when (and (animation-play-automatically a) (animation-clips a) (null (%animation-states a)))
    (play-animation a (or (animation-default-clip a) (clip-name (first (animation-clips a)))))))

(defun play-animation (anim name &key (crossfade 0) (speed 1.0) (from 0.0))
  "Play the clip NAME (or a clip) on ANIM from FROM seconds: at once, or fading the others out over CROSSFADE seconds."
  (let ((clip (or (find-clip anim name) (error "no clip ~S on ~S" name anim))))
    (if (plusp crossfade)
        (progn
          (dolist (s (%animation-states anim))
            (setf (state-target s) 0.0 (state-fade s) (/ 1.0 crossfade)))
          (push (make-anim-state :clip clip :time (f from) :speed (f speed) :weight 0.0 :target 1.0
                                 :fade (/ 1.0 crossfade))
                (%animation-states anim)))
        (setf (%animation-states anim)
              (list (make-anim-state :clip clip :time (f from) :speed (f speed)))))
    clip))

(defun crossfade-animation (anim name &optional (seconds 0.3) &rest keys)
  (apply #'play-animation anim name :crossfade seconds keys))

(defun stop-animation (anim &optional name)
  "Stop every clip on ANIM, or only NAME; the pose stays where it was."
  (setf (%animation-states anim)
        (if name (remove-if (lambda (s) (equal (clip-name (state-clip s)) name)) (%animation-states anim)) '())))

(defun %main-state (anim)
  (let ((best nil))
    (dolist (s (%animation-states anim) best)
      (when (or (null best) (> (state-target s) (state-target best))) (setf best s)))))

(defun animation-playing-p (anim &optional name)
  (some (lambda (s) (and (not (state-done s)) (or (null name) (equal (clip-name (state-clip s)) name))
                         (plusp (state-target s))))
        (%animation-states anim)))

(defun animation-time (anim)
  (let ((s (%main-state anim))) (if s (state-time s) 0.0)))

(defun animation-normalized-time (anim)
  (let ((s (%main-state anim)))
    (if (and s (plusp (clip-length (state-clip s)))) (/ (state-time s) (clip-length (state-clip s))) 0.0)))

(defun %fire-events (anim clip t0 t1)
  "Events of CLIP between times T0 (exclusive) and T1 (inclusive), on the clip's unwrapped clock."
  (let ((len (clip-length clip)) (events (clip-events clip)))
    (when (and events (> t1 t0))
      (if (or (member (clip-wrap clip) '(:once :clamp)) (<= len 0))
          (dolist (e events) (when (and (> (car e) t0) (<= (car e) t1)) (funcall (cdr e) anim)))
          ;; looping: each pass of the clip in turn
          (let ((cycle (floor t0 len)))
            (loop
              (let ((base (* cycle len)))
                (when (> base t1) (return))
                (dolist (e events)
                  (let ((at (+ base (if (and (eq (clip-wrap clip) :ping-pong) (oddp cycle)) (- len (car e)) (car e)))))
                    (when (and (> at t0) (<= at t1)) (funcall (cdr e) anim))))
                (incf cycle))))))))

(defun %anim-target (root path)
  (if (or (null path) (string= path "")) root (find-child root path)))

(defun %apply-property (target property value)
  (cond ((eq property :position) (setf (local-position target) value))
        ((eq property :rotation) (setf (local-rotation target) value))
        ((eq property :scale) (setf (local-scale target) value))
        ((and (consp property) (eq (first property) :field))
         (let ((c (get-component target (second property))))
           (when c (setf (slot-value c (third property)) value))))))

(defun %current-property (target property)
  (cond ((eq property :position) (local-position target))
        ((eq property :rotation) (local-rotation target))
        ((eq property :scale) (local-scale target))
        ((and (consp property) (eq (first property) :field))
         (let ((c (get-component target (second property))))
           (and c (slot-value c (third property)))))))

(defmethod update ((a animation))
  (let ((dt (delta-time)) (states (%animation-states a)))
    (when states
      ;; the clocks and the weights
      (dolist (s states)
        (let* ((t0 (state-time s)) (t1 (+ t0 (* dt (state-speed s)))) (clip (state-clip s)))
          (setf (state-time s) t1)
          (%fire-events a clip t0 t1)
          (when (and (member (clip-wrap clip) '(:once)) (>= t1 (clip-length clip)))
            (setf (state-done s) t))
          (when (/= (state-weight s) (state-target s))
            (setf (state-weight s) (move-towards (state-weight s) (state-target s) (* dt (state-fade s)))))))
      ;; the pose: each bound property's weighted values
      (let ((acc (make-hash-table :test 'equal)) (root (game-object-of a)))
        (dolist (s states)
          (when (plusp (state-weight s))
            (dolist (sample (clip-sample (state-clip s) (state-time s)))
              (push (cons (third sample) (state-weight s)) (gethash (list (first sample) (second sample)) acc)))))
        (maphash (lambda (key vals)
                   (destructuring-bind (path property) key
                     (let ((target (%anim-target root path)))
                       (when target
                         (let* ((total (reduce #'+ vals :key #'cdr))
                                (quat (eq property :rotation))
                                (first-v (car (first vals)))
                                (v (if (= (length vals) 1)
                                       first-v
                                       (let ((sum (%zero-like first-v)))
                                         (dolist (p vals sum)
                                           (let ((x (car p)) (w (/ (cdr p) total)))
                                             ;; quaternions summed on one side of the sphere
                                             (when (and quat (< (quat-dot x first-v) 0)) (setf x (vneg x)))
                                             (setf sum (%v+ sum (%v* x w))))))))
                                (v (if quat (quat-normalize v) v)))
                           ;; less than full weight: blended with the pose it had
                           (when (< total 0.999)
                             (let ((cur (%current-property target property)))
                               (when cur (setf v (%lerp-value cur v total quat)))))
                           (%apply-property target property (if (numberp v) v (vcopy v))))))))
                 acc))
      ;; finished and faded-out states go
      (setf (%animation-states a)
            (remove-if (lambda (s) (or (and (<= (state-target s) 0) (<= (state-weight s) 0))
                                       (state-done s)))
                       (%animation-states a))))))
