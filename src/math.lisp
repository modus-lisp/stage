;;;; math.lisp -- vectors, quaternions, 4x4 matrices, rays, boxes, planes and frusta, in single-floats.
;;;;
;;;; THE CONVENTIONS, glTF's and hello3d's: right-handed, +Y up, a camera looks down -Z, so a transform's FORWARD is
;;;; its -Z.  Matrices are column-major (element (row r, column c) at index c*4+r), as Metal, HLSL's column_major
;;;; and WebGPU read them, and a matrix applies to a column vector on its right: M*v.  Clip-space depth runs 0 (near)
;;;; to 1 (far), Metal's, Direct3D's and WebGPU's.  Angles are radians.
;;;;
;;;; A vector is a fresh (simple-array single-float (3)) -- or (2) or (4) -- and every function here returns a new
;;;; one, so values can be kept without copying.  The ! forms (V+! and friends) write into their first argument, for
;;;; loops that should not allocate.

(in-package #:stage)

(defexport vec2 vec3 vec4 vx vy vz vw vec3-p vcopy v+ v- v* v/ v*v vneg vdot vcross vlength vlength-sq vnormalize
  vdistance vdistance-sq vlerp vmin vmax vclamp-length vproject vproject-on-plane vreflect vangle v= v+! v-! v*!
  vset! vzero +up+ +down+ +right+ +left+ +forward+ +back+ +one+ +zero+
  quat quat-identity quat* quat-rotate quat-axis-angle quat-euler quat-to-euler quat-conjugate quat-inverse
  quat-normalize quat-dot quat-slerp quat-nlerp quat-look-rotation quat-from-to quat-angle quat-rotate-towards
  quat-to-axis-angle
  mat4 mat4-identity mat4* mat4-trs mat4-translation mat4-scaling mat4-rotation mat4-inverse mat4-transpose
  mat4-point mat4-direction mat4-perspective mat4-fov mat4-frustum mat4-orthographic mat4-look-at mat4-decompose mat4-from-list
  mat4-column mat4-ref
  clampf lerpf inverse-lerp smoothstep move-towards smooth-damp repeatf ping-pong delta-angle approx= deg rad
  +pi+ +2pi+
  ray make-ray ray-origin ray-direction ray-point
  aabb make-aabb aabb-min aabb-max aabb-center aabb-extents aabb-size aabb-from-points aabb-merge aabb-transform
  aabb-contains-p aabb-overlap-p aabb-closest-point aabb-expand
  plane make-plane plane-normal plane-d plane-from-points plane-distance
  frustum-planes frustum-aabb-p frustum-sphere-p
  ray-aabb ray-sphere ray-plane ray-triangle closest-point-on-segment)

(deftype vec () '(simple-array single-float (*)))

(defconstant +pi+ (float pi 1.0))
(defconstant +2pi+ (float (* 2 pi) 1.0))

(declaim (inline f vec3 vx vy vz vw))
(defun f (x) (if (typep x 'single-float) x (float x 1.0)))

(defmacro %vec (&rest xs)
  "A fresh vector of the single-float expressions XS, stored as they are: no call, so the float locals around it
   stay unboxed on Modus (where any call in a scope boxes them all)."
  (let ((r (gensym "V")))
    `(let ((,r (make-array ,(length xs) :element-type 'single-float)))
       (declare (type vec ,r))
       ,@(loop for x in xs for i from 0 collect `(setf (aref ,r ,i) ,x))
       ,r)))

;; Declarations: Modus compiles float arithmetic unboxed only when the operands' types are declared, and only the
;; (TYPE VEC ...) form of a declaration counts (not (VEC ...), not THE) -- so the hot functions below say so.

;;; ---- scalars ----------------------------------------------------------------------------------------------------

(defun clampf (x lo hi) (max lo (min hi x)))
(defun lerpf (a b u) (+ a (* (- b a) u)))
(defun inverse-lerp (a b x) (if (= a b) 0.0 (f (/ (- x a) (- b a)))))
(defun smoothstep (a b x) (let ((u (clampf (inverse-lerp a b x) 0.0 1.0))) (* u u (- 3 (* 2 u)))))
(defun deg (radians) (f (* radians (/ 180 pi))))
(defun rad (degrees) (f (* degrees (/ pi 180))))
(defun approx= (a b &optional (eps 1e-4)) (<= (abs (- a b)) eps))

(defun move-towards (current target max-delta)
  "CURRENT moved toward TARGET by at most MAX-DELTA."
  (if (<= (abs (- target current)) max-delta) (f target) (f (+ current (* (signum (- target current)) max-delta)))))

(defun repeatf (x len) (f (- x (* (floor x len) len))))
(defun ping-pong (x len) (let ((u (repeatf x (* 2 len)))) (f (- len (abs (- u len))))))

(defun delta-angle (a b)
  "The shortest turn from angle A to angle B, in -pi..pi."
  (let ((d (repeatf (- b a) +2pi+))) (if (> d +pi+) (- d +2pi+) d)))

(defun smooth-damp (current target velocity smooth-time dt &optional (max-speed most-positive-single-float))
  "A critically damped spring from CURRENT to TARGET reached in about SMOOTH-TIME: (values new velocity)."
  (let* ((st (max 0.0001 smooth-time)) (omega (/ 2.0 st)) (x (* omega dt))
         (e (/ 1.0 (+ 1.0 x (* 0.48 x x) (* 0.235 x x x))))
         (max-change (* max-speed st))
         (change (clampf (- current target) (- max-change) max-change))
         (to (- current change))
         (temp (* (+ velocity (* omega change)) dt))
         (v (* (- velocity (* omega temp)) e))
         (out (+ to (* (+ change temp) e))))
    (when (eq (> (- target current) 0) (> out target)) (setf out target v (/ (- out target) dt)))
    (values (f out) (f v))))

;;; ---- vectors -----------------------------------------------------------------------------------------------------

(defun vec2 (&optional (x 0) (y 0))
  (let ((v (make-array 2 :element-type 'single-float))) (setf (aref v 0) (f x) (aref v 1) (f y)) v))

(defun vec3 (&optional (x 0) (y 0) (z 0))
  (let ((v (make-array 3 :element-type 'single-float)))
    (setf (aref v 0) (f x) (aref v 1) (f y) (aref v 2) (f z)) v))

(defun vec4 (&optional (x 0) (y 0) (z 0) (w 0))
  (let ((v (make-array 4 :element-type 'single-float)))
    (setf (aref v 0) (f x) (aref v 1) (f y) (aref v 2) (f z) (aref v 3) (f w)) v))

(defun vec3-p (x) (and (typep x '(simple-array single-float (*))) (= (length x) 3)))

(defun vx (v) (declare (type vec v)) (aref v 0))
(defun vy (v) (declare (type vec v)) (aref v 1))
(defun vz (v) (declare (type vec v)) (aref v 2))
(defun vw (v) (declare (type vec v)) (aref v 3))
(defun (setf vx) (x v) (setf (aref v 0) (f x)))
(defun (setf vy) (x v) (setf (aref v 1) (f x)))
(defun (setf vz) (x v) (setf (aref v 2) (f x)))
(defun (setf vw) (x v) (setf (aref v 3) (f x)))

(defun vzero (&optional (n 3)) (make-array n :element-type 'single-float :initial-element 0.0))
(defun vcopy (v) (copy-seq v))

(defmacro %vmap ((a &rest more) expr)
  "A fresh vector the length of A, each lane EXPR with A and MORE bound to that lane's values."
  (let ((out (gensym)) (i (gensym)) (av (gensym)) (mv (loop for nil in more collect (gensym))))
    `(let* ((,av ,a) ,@(mapcar #'list mv more)
            (,out (make-array (length ,av) :element-type 'single-float)))
       (declare (type vec ,av ,out ,@mv))
       (dotimes (,i (length ,av) ,out)
         (setf (aref ,out ,i)
               (f (let ((,a (aref ,av ,i)) ,@(loop for m in more for v in mv collect `(,m (aref ,v ,i)))) ,expr)))))))

(defun v+ (a b &rest more)
  (let ((r (%vmap (a b) (+ a b)))) (dolist (m more r) (setf r (%vmap (r m) (+ r m))))))
(defun v- (a &optional b) (if b (%vmap (a b) (- a b)) (%vmap (a) (- a))))
(defun vneg (a) (%vmap (a) (- a)))
(defun v* (a s)
  (if (numberp a)
      (let ((s0 (f a))) (declare (type single-float s0)) (%vmap (s) (* s s0)))
      (let ((s (f s))) (declare (type single-float s)) (%vmap (a) (* a s)))))
(defun v/ (a s) (let ((s (f s))) (declare (type single-float s)) (%vmap (a) (/ a s))))
(defun v*v (a b) (%vmap (a b) (* a b)))
(defun vmin (a b) (%vmap (a b) (min a b)))
(defun vmax (a b) (%vmap (a b) (max a b)))
(defun vlerp (a b u) (let ((u (f u))) (declare (type single-float u)) (%vmap (a b) (+ a (* (- b a) u)))))

(defun vdot (a b) (declare (type vec a b)) (let ((s 0.0)) (dotimes (i (length a) s) (incf s (* (aref a i) (aref b i))))))
(defun vlength-sq (a) (vdot a a))
(defun vlength (a) (sqrt (vlength-sq a)))
(defun vdistance-sq (a b) (declare (type vec a b)) (let ((s 0.0)) (dotimes (i (length a) s) (let ((d (- (aref a i) (aref b i)))) (incf s (* d d))))))
(defun vdistance (a b) (sqrt (vdistance-sq a b)))

(defun vnormalize (a)
  "A in the same direction, length 1; the zero vector stays zero."
  (let ((l (vlength a))) (if (< l 1e-12) (vzero (length a)) (v/ a l))))

(defun vcross (a b)
  (declare (type vec a b))
  (%vec (- (* (aref a 1) (aref b 2)) (* (aref a 2) (aref b 1)))
        (- (* (aref a 2) (aref b 0)) (* (aref a 0) (aref b 2)))
        (- (* (aref a 0) (aref b 1)) (* (aref a 1) (aref b 0)))))

(defun vclamp-length (a max-length)
  (let ((l (vlength a))) (if (> l max-length) (v* a (/ max-length l)) (vcopy a))))

(defun vproject (a onto)
  (let ((d (vlength-sq onto))) (if (< d 1e-12) (vzero (length a)) (v* onto (/ (vdot a onto) d)))))

(defun vproject-on-plane (a normal) (v- a (vproject a normal)))
(defun vreflect (a normal) (v- a (v* normal (* 2 (vdot a normal)))))

(defun vangle (a b)
  "The angle between A and B, 0..pi."
  (let ((d (sqrt (* (vlength-sq a) (vlength-sq b)))))
    (if (< d 1e-12) 0.0 (f (acos (clampf (/ (vdot a b) d) -1.0 1.0))))))

(defun v= (a b &optional (eps 1e-4))
  (and (= (length a) (length b)) (every (lambda (x y) (<= (abs (- x y)) eps)) a b)))

(defun vset! (v x y z &optional w)
  (setf (aref v 0) (f x) (aref v 1) (f y) (aref v 2) (f z))
  (when w (setf (aref v 3) (f w)))
  v)
(defun v+! (a b) (declare (type vec a b)) (dotimes (i (length a) a) (incf (aref a i) (aref b i))))
(defun v-! (a b) (declare (type vec a b)) (dotimes (i (length a) a) (decf (aref a i) (aref b i))))
(defun v*! (a s)
  (let ((s (f s))) (declare (type vec a) (type single-float s))
    (dotimes (i (length a) a) (setf (aref a i) (* (aref a i) s)))))

;; fresh each call: a vector handed out is the caller's to change
(defun +zero+ () (vec3 0 0 0))
(defun +one+ () (vec3 1 1 1))
(defun +up+ () (vec3 0 1 0))
(defun +down+ () (vec3 0 -1 0))
(defun +right+ () (vec3 1 0 0))
(defun +left+ () (vec3 -1 0 0))
(defun +forward+ () (vec3 0 0 -1))
(defun +back+ () (vec3 0 0 1))

;;; ---- quaternions: (x y z w), w the real part ---------------------------------------------------------------------

(defun quat (&optional (x 0) (y 0) (z 0) (w 1)) (vec4 x y z w))
(defun quat-identity () (quat 0 0 0 1))

(defun %quat*2 (a b)
  (declare (type vec a b))
  (let ((ax (aref a 0)) (ay (aref a 1)) (az (aref a 2)) (aw (aref a 3))
        (bx (aref b 0)) (by (aref b 1)) (bz (aref b 2)) (bw (aref b 3)))
    (declare (type single-float ax ay az aw bx by bz bw))
    (%vec (- (+ (* aw bx) (* ax bw) (* ay bz)) (* az by))
          (- (+ (* aw by) (* ay bw) (* az bx)) (* ax bz))
          (- (+ (* aw bz) (* ax by) (* az bw)) (* ay bx))
          (- (* aw bw) (* ax bx) (* ay by) (* az bz)))))

(defun quat* (a b &rest more)
  "A times B: B's rotation first, then A's."
  (let ((r (%quat*2 a b))) (if more (apply #'quat* r more) r)))

(defun quat-conjugate (q) (declare (type vec q)) (%vec (- (aref q 0)) (- (aref q 1)) (- (aref q 2)) (aref q 3)))
(defun quat-dot (a b) (vdot a b))

(defun quat-inverse (q)
  (let ((n (vlength-sq q))) (if (< n 1e-12) (quat-identity) (v/ (quat-conjugate q) n))))

(defun quat-normalize (q) (let ((l (vlength q))) (if (< l 1e-12) (quat-identity) (v/ q l))))

(defun quat-rotate (q v)
  "V turned by the unit quaternion Q."
  (declare (type vec q v))
  (let* ((qx (aref q 0)) (qy (aref q 1)) (qz (aref q 2)) (qw (aref q 3))
         (vx (aref v 0)) (vy (aref v 1)) (vz (aref v 2))
         ;; t = 2 q.xyz x v ; v' = v + w t + q.xyz x t
         (tx (* 2.0 (- (* qy vz) (* qz vy)))) (ty (* 2.0 (- (* qz vx) (* qx vz)))) (tz (* 2.0 (- (* qx vy) (* qy vx)))))
    (declare (type single-float qx qy qz qw vx vy vz tx ty tz))
    (%vec (+ vx (* qw tx) (- (* qy tz) (* qz ty)))
          (+ vy (* qw ty) (- (* qz tx) (* qx tz)))
          (+ vz (* qw tz) (- (* qx ty) (* qy tx))))))

(defun quat-axis-angle (axis angle)
  (let* ((a (vnormalize axis)) (s (sin (/ angle 2))))
    (quat (* (vx a) s) (* (vy a) s) (* (vz a) s) (cos (/ angle 2)))))

(defun quat-to-axis-angle (q)
  "(values axis angle) of the unit quaternion Q."
  (let* ((q (if (< (aref q 3) 0) (vneg q) q)) (w (clampf (aref q 3) -1.0 1.0)) (s (sqrt (- 1 (* w w)))))
    (values (if (< s 1e-6) (vec3 1 0 0) (vec3 (/ (aref q 0) s) (/ (aref q 1) s) (/ (aref q 2) s)))
            (f (* 2 (acos w))))))

(defun quat-euler (x y z)
  "The rotation of X about the x axis (pitch), Y about y (yaw) and Z about z (roll), applied Z, then X, then Y --
   so yaw is about the world's vertical whatever the pitch, as a camera or a character turns."
  (quat* (quat-axis-angle (vec3 0 1 0) y) (quat-axis-angle (vec3 1 0 0) x) (quat-axis-angle (vec3 0 0 1) z)))

(defun quat-to-euler (q)
  "(values x y z) with (QUAT-EULER x y z) = Q."
  (let* ((qx (aref q 0)) (qy (aref q 1)) (qz (aref q 2)) (qw (aref q 3))
         ;; R = Ry Rx Rz: element (1,2) = -sin x
         (sinx (clampf (* 2 (- (* qw qx) (* qy qz))) -1.0 1.0)))
    (if (> (abs sinx) 0.9999)
        ;; gimbal lock: put it all in yaw
        (values (f (* (signum sinx) (/ pi 2)))
                (f (* 2 (atan qy qw)))
                0.0)
        (values (f (asin sinx))
                (f (atan (* 2 (+ (* qx qz) (* qw qy))) (- 1 (* 2 (+ (* qx qx) (* qy qy))))))
                (f (atan (* 2 (+ (* qx qy) (* qw qz))) (- 1 (* 2 (+ (* qx qx) (* qz qz))))))))))

(defun quat-nlerp (a b u)
  (quat-normalize (vlerp a (if (< (quat-dot a b) 0) (vneg b) b) u)))

(defun quat-slerp (a b u)
  "The rotation U of the way from A to B along the shorter arc."
  (let* ((d (quat-dot a b)) (b (if (< d 0) (vneg b) b)) (d (abs d)))
    (if (> d 0.9995)
        (quat-nlerp a b u)
        (let* ((theta (acos (min 1.0 d))) (s (sin theta))
               (wa (/ (sin (* (- 1 u) theta)) s)) (wb (/ (sin (* u theta)) s)))
          (v+ (v* a wa) (v* b wb))))))

(defun quat-angle (a b)
  "The angle of the rotation between A and B, 0..pi."
  (f (* 2 (acos (min 1.0 (abs (quat-dot (quat-normalize a) (quat-normalize b))))))))

(defun quat-rotate-towards (from to max-radians)
  (let ((angle (quat-angle from to)))
    (if (< angle 1e-6) (vcopy to) (quat-slerp from to (min 1.0 (/ max-radians angle))))))

(defun %quat-from-basis (r u b)
  "The rotation whose x axis is R, y axis U and z axis B (orthonormal, right-handed)."
  (let ((m00 (vx r)) (m10 (vy r)) (m20 (vz r))
        (m01 (vx u)) (m11 (vy u)) (m21 (vz u))
        (m02 (vx b)) (m12 (vy b)) (m22 (vz b)))
    (let ((tr (+ m00 m11 m22)))
      (quat-normalize
       (cond ((> tr 0) (let ((s (* 2 (sqrt (+ tr 1)))))
                         (quat (/ (- m21 m12) s) (/ (- m02 m20) s) (/ (- m10 m01) s) (* 0.25 s))))
             ((and (> m00 m11) (> m00 m22))
              (let ((s (* 2 (sqrt (+ 1 m00 (- m11) (- m22))))))
                (quat (* 0.25 s) (/ (+ m01 m10) s) (/ (+ m02 m20) s) (/ (- m21 m12) s))))
             ((> m11 m22)
              (let ((s (* 2 (sqrt (+ 1 m11 (- m00) (- m22))))))
                (quat (/ (+ m01 m10) s) (* 0.25 s) (/ (+ m12 m21) s) (/ (- m02 m20) s))))
             (t (let ((s (* 2 (sqrt (+ 1 m22 (- m00) (- m11))))))
                  (quat (/ (+ m02 m20) s) (/ (+ m12 m21) s) (* 0.25 s) (/ (- m10 m01) s)))))))))

(defun quat-look-rotation (forward &optional (up (vec3 0 1 0)))
  "The rotation that turns -Z (a transform's forward) to FORWARD, with +Y as near UP as it can be."
  (let* ((b (vnormalize (vneg forward)))                       ; local +Z points backwards
         (r (vcross up b)))
    (when (< (vlength-sq r) 1e-10)                             ; looking straight along UP: any right will do
      (setf r (vcross (if (< (abs (vx b)) 0.9) (vec3 1 0 0) (vec3 0 0 1)) b)))
    (let* ((r (vnormalize r)) (u (vcross b r)))
      (%quat-from-basis r u b))))

(defun quat-from-to (from to)
  "The shortest rotation taking direction FROM to direction TO."
  (let* ((a (vnormalize from)) (b (vnormalize to)) (d (vdot a b)))
    (cond ((> d 0.999999) (quat-identity))
          ((< d -0.999999)
           (let ((axis (vcross (vec3 1 0 0) a)))
             (when (< (vlength-sq axis) 1e-6) (setf axis (vcross (vec3 0 1 0) a)))
             (quat-axis-angle axis +pi+)))
          (t (let ((c (vcross a b))) (quat-normalize (quat (vx c) (vy c) (vz c) (+ 1 d))))))))

;;; ---- 4x4 matrices, column-major ----------------------------------------------------------------------------------

(defun mat4 () (make-array 16 :element-type 'single-float :initial-element 0.0))
(defun mat4-ref (m row col) (declare (type vec m)) (aref m (+ (* col 4) row)))
(defun (setf mat4-ref) (x m row col) (setf (aref m (+ (* col 4) row)) (f x)))

(defun mat4-identity ()
  (let ((m (mat4))) (setf (aref m 0) 1.0 (aref m 5) 1.0 (aref m 10) 1.0 (aref m 15) 1.0) m))

(defun mat4-from-list (list)
  "A matrix of 16 numbers in column-major order (glTF's)."
  (let ((m (mat4))) (loop for x in (coerce list 'list) for i below 16 do (setf (aref m i) (f x))) m))

(defun mat4-column (m c) (vec4 (aref m (* c 4)) (aref m (+ 1 (* c 4))) (aref m (+ 2 (* c 4))) (aref m (+ 3 (* c 4)))))

(defun mat4* (a b &rest more)
  "A times B: B applies first."
  (declare (type vec a b))
  (let ((c (mat4)))
    (declare (type vec c))
    (dotimes (col 4)
      (dotimes (row 4)
        (setf (aref c (+ (* col 4) row))
              (+ (* (aref a row) (aref b (* col 4)))
                 (* (aref a (+ 4 row)) (aref b (+ (* col 4) 1)))
                 (* (aref a (+ 8 row)) (aref b (+ (* col 4) 2)))
                 (* (aref a (+ 12 row)) (aref b (+ (* col 4) 3)))))))
    (if more (apply #'mat4* c more) c)))

(defun mat4-translation (x &optional y z)
  (multiple-value-bind (x y z) (if (numberp x) (values x y z) (values (vx x) (vy x) (vz x)))
    (let ((m (mat4-identity))) (setf (aref m 12) (f x) (aref m 13) (f y) (aref m 14) (f z)) m)))

(defun mat4-scaling (x &optional y z)
  (multiple-value-bind (x y z) (cond ((not (numberp x)) (values (vx x) (vy x) (vz x)))
                                     (y (values x y z))
                                     (t (values x x x)))
    (let ((m (mat4))) (setf (aref m 0) (f x) (aref m 5) (f y) (aref m 10) (f z) (aref m 15) 1.0) m)))

(defun mat4-rotation (q)
  (mat4-trs (vec3 0 0 0) q (vec3 1 1 1)))

(defun mat4-trs (position rotation scale)
  "Translate by POSITION, rotate by the unit quaternion ROTATION, scale by SCALE (a vec3) -- scale first."
  (declare (type vec position rotation scale))
  (let* ((x (aref rotation 0)) (y (aref rotation 1)) (z (aref rotation 2)) (w (aref rotation 3))
         (sx (aref scale 0)) (sy (aref scale 1)) (sz (aref scale 2))
         (m (mat4)))
    (declare (type vec m))
    (declare (type single-float x y z w sx sy sz))
    (setf (aref m 0) (* sx (- 1.0 (* 2.0 (+ (* y y) (* z z)))))
          (aref m 1) (* sx 2.0 (+ (* x y) (* z w)))
          (aref m 2) (* sx 2.0 (- (* x z) (* y w)))
          (aref m 4) (* sy 2.0 (- (* x y) (* z w)))
          (aref m 5) (* sy (- 1.0 (* 2.0 (+ (* x x) (* z z)))))
          (aref m 6) (* sy 2.0 (+ (* y z) (* x w)))
          (aref m 8) (* sz 2.0 (+ (* x z) (* y w)))
          (aref m 9) (* sz 2.0 (- (* y z) (* x w)))
          (aref m 10) (* sz (- 1.0 (* 2.0 (+ (* x x) (* y y)))))
          (aref m 12) (aref position 0) (aref m 13) (aref position 1) (aref m 14) (aref position 2)
          (aref m 15) 1.0)
    m))

(defun mat4-transpose (m)
  (declare (type vec m))
  (let ((r (mat4)))
    (declare (type vec r)) (dotimes (c 4 r) (dotimes (rw 4) (setf (aref r (+ (* rw 4) c)) (aref m (+ (* c 4) rw)))))))

(defun mat4-inverse (m)
  "M's inverse (cofactors); the identity if M is singular."
  (declare (type vec m))
  (let ((inv (mat4)))
    (declare (type vec inv))
    (macrolet ((m (i) `(aref m ,i)) (o (i) `(aref inv ,i)))
      (setf (o 0) (+ (* (m 5) (m 10) (m 15)) (- (* (m 5) (m 11) (m 14))) (- (* (m 9) (m 6) (m 15)))
                     (* (m 9) (m 7) (m 14)) (* (m 13) (m 6) (m 11)) (- (* (m 13) (m 7) (m 10))))
            (o 4) (+ (- (* (m 4) (m 10) (m 15))) (* (m 4) (m 11) (m 14)) (* (m 8) (m 6) (m 15))
                     (- (* (m 8) (m 7) (m 14))) (- (* (m 12) (m 6) (m 11))) (* (m 12) (m 7) (m 10)))
            (o 8) (+ (* (m 4) (m 9) (m 15)) (- (* (m 4) (m 11) (m 13))) (- (* (m 8) (m 5) (m 15)))
                     (* (m 8) (m 7) (m 13)) (* (m 12) (m 5) (m 11)) (- (* (m 12) (m 7) (m 9))))
            (o 12) (+ (- (* (m 4) (m 9) (m 14))) (* (m 4) (m 10) (m 13)) (* (m 8) (m 5) (m 14))
                      (- (* (m 8) (m 6) (m 13))) (- (* (m 12) (m 5) (m 10))) (* (m 12) (m 6) (m 9)))
            (o 1) (+ (- (* (m 1) (m 10) (m 15))) (* (m 1) (m 11) (m 14)) (* (m 9) (m 2) (m 15))
                     (- (* (m 9) (m 3) (m 14))) (- (* (m 13) (m 2) (m 11))) (* (m 13) (m 3) (m 10)))
            (o 5) (+ (* (m 0) (m 10) (m 15)) (- (* (m 0) (m 11) (m 14))) (- (* (m 8) (m 2) (m 15)))
                     (* (m 8) (m 3) (m 14)) (* (m 12) (m 2) (m 11)) (- (* (m 12) (m 3) (m 10))))
            (o 9) (+ (- (* (m 0) (m 9) (m 15))) (* (m 0) (m 11) (m 13)) (* (m 8) (m 1) (m 15))
                     (- (* (m 8) (m 3) (m 13))) (- (* (m 12) (m 1) (m 11))) (* (m 12) (m 3) (m 9)))
            (o 13) (+ (* (m 0) (m 9) (m 14)) (- (* (m 0) (m 10) (m 13))) (- (* (m 8) (m 1) (m 14)))
                      (* (m 8) (m 2) (m 13)) (* (m 12) (m 1) (m 10)) (- (* (m 12) (m 2) (m 9))))
            (o 2) (+ (* (m 1) (m 6) (m 15)) (- (* (m 1) (m 7) (m 14))) (- (* (m 5) (m 2) (m 15)))
                     (* (m 5) (m 3) (m 14)) (* (m 13) (m 2) (m 7)) (- (* (m 13) (m 3) (m 6))))
            (o 6) (+ (- (* (m 0) (m 6) (m 15))) (* (m 0) (m 7) (m 14)) (* (m 4) (m 2) (m 15))
                     (- (* (m 4) (m 3) (m 14))) (- (* (m 12) (m 2) (m 7))) (* (m 12) (m 3) (m 6)))
            (o 10) (+ (* (m 0) (m 5) (m 15)) (- (* (m 0) (m 7) (m 13))) (- (* (m 4) (m 1) (m 15)))
                      (* (m 4) (m 3) (m 13)) (* (m 12) (m 1) (m 7)) (- (* (m 12) (m 3) (m 5))))
            (o 14) (+ (- (* (m 0) (m 5) (m 14))) (* (m 0) (m 6) (m 13)) (* (m 4) (m 1) (m 14))
                      (- (* (m 4) (m 2) (m 13))) (- (* (m 12) (m 1) (m 6))) (* (m 12) (m 2) (m 5)))
            (o 3) (+ (- (* (m 1) (m 6) (m 11))) (* (m 1) (m 7) (m 10)) (* (m 5) (m 2) (m 11))
                     (- (* (m 5) (m 3) (m 10))) (- (* (m 9) (m 2) (m 7))) (* (m 9) (m 3) (m 6)))
            (o 7) (+ (* (m 0) (m 6) (m 11)) (- (* (m 0) (m 7) (m 10))) (- (* (m 4) (m 2) (m 11)))
                     (* (m 4) (m 3) (m 10)) (* (m 8) (m 2) (m 7)) (- (* (m 8) (m 3) (m 6))))
            (o 11) (+ (- (* (m 0) (m 5) (m 11))) (* (m 0) (m 7) (m 9)) (* (m 4) (m 1) (m 11))
                      (- (* (m 4) (m 3) (m 9))) (- (* (m 8) (m 1) (m 7))) (* (m 8) (m 3) (m 5)))
            (o 15) (+ (* (m 0) (m 5) (m 10)) (- (* (m 0) (m 6) (m 9))) (- (* (m 4) (m 1) (m 10)))
                      (* (m 4) (m 2) (m 9)) (* (m 8) (m 1) (m 6)) (- (* (m 8) (m 2) (m 5)))))
      (let ((det (+ (* (m 0) (o 0)) (* (m 1) (o 4)) (* (m 2) (o 8)) (* (m 3) (o 12)))))
        (if (< (abs det) 1e-30)
            (mat4-identity)
            (let ((k (/ 1.0 det))) (dotimes (i 16 inv) (setf (aref inv i) (* (aref inv i) k)))))))))

(defun mat4-point (m p)
  "The point P (a vec3) moved by M, divided through by w."
  (declare (type vec m p))
  (let* ((x (aref p 0)) (y (aref p 1)) (z (aref p 2))
         (w0 (+ (* (aref m 3) x) (* (aref m 7) y) (* (aref m 11) z) (aref m 15)))
         (w (if (= w0 0.0) 1.0 w0)))
    (declare (type single-float x y z w0 w))
    (%vec (/ (+ (* (aref m 0) x) (* (aref m 4) y) (* (aref m 8) z) (aref m 12)) w)
          (/ (+ (* (aref m 1) x) (* (aref m 5) y) (* (aref m 9) z) (aref m 13)) w)
          (/ (+ (* (aref m 2) x) (* (aref m 6) y) (* (aref m 10) z) (aref m 14)) w))))

(defun mat4-direction (m d)
  "The direction D turned and scaled by M, not moved."
  (declare (type vec m d))
  (let ((x (aref d 0)) (y (aref d 1)) (z (aref d 2)))
    (declare (type single-float x y z))
    (%vec (+ (* (aref m 0) x) (* (aref m 4) y) (* (aref m 8) z))
          (+ (* (aref m 1) x) (* (aref m 5) y) (* (aref m 9) z))
          (+ (* (aref m 2) x) (* (aref m 6) y) (* (aref m 10) z)))))

(defun mat4-perspective (fovy aspect near far)
  "Right-handed, looking down -Z, FOVY the vertical field of view; depth 0 at NEAR to 1 at FAR."
  (let ((m (mat4)) (k (/ 1.0 (tan (/ fovy 2.0)))))
    (setf (aref m 0) (f (/ k aspect))
          (aref m 5) (f k)
          (aref m 10) (f (/ far (- near far)))
          (aref m 11) -1.0
          (aref m 14) (f (/ (* near far) (- near far))))
    m))

(defun mat4-frustum (left right bottom top near far)
  "A perspective from the near plane's edges (an off-centre frustum), looking down -Z; depth 0 at NEAR to 1 at FAR."
  (let ((m (mat4)))
    (setf (aref m 0) (f (/ (* 2 near) (- right left)))
          (aref m 5) (f (/ (* 2 near) (- top bottom)))
          (aref m 8) (f (/ (+ right left) (- right left)))
          (aref m 9) (f (/ (+ top bottom) (- top bottom)))
          (aref m 10) (f (/ far (- near far)))
          (aref m 11) -1.0
          (aref m 14) (f (/ (* near far) (- near far))))
    m))

(defun mat4-fov (left right up down near far)
  "A headset eye's perspective: LEFT RIGHT UP DOWN the angles (radians) of its field's edges from the view
   direction, left and down negative."
  (mat4-frustum (* near (tan left)) (* near (tan right)) (* near (tan down)) (* near (tan up)) near far))

(defun mat4-orthographic (left right bottom top near far)
  "A box seen straight on, looking down -Z; depth 0 at NEAR to 1 at FAR."
  (let ((m (mat4)))
    (setf (aref m 0) (f (/ 2 (- right left)))
          (aref m 5) (f (/ 2 (- top bottom)))
          (aref m 10) (f (/ 1 (- near far)))
          (aref m 12) (f (/ (+ right left) (- left right)))
          (aref m 13) (f (/ (+ top bottom) (- bottom top)))
          (aref m 14) (f (/ near (- near far)))
          (aref m 15) 1.0)
    m))

(defun mat4-look-at (eye target &optional (up (vec3 0 1 0)))
  "The view matrix of an eye at EYE looking at TARGET."
  (mat4-inverse (mat4-trs eye (quat-look-rotation (v- target eye) up) (vec3 1 1 1))))

(defun mat4-decompose (m)
  "(values position rotation scale) of an affine M with no shear."
  (let* ((c0 (vec3 (aref m 0) (aref m 1) (aref m 2)))
         (c1 (vec3 (aref m 4) (aref m 5) (aref m 6)))
         (c2 (vec3 (aref m 8) (aref m 9) (aref m 10)))
         (sx (vlength c0)) (sy (vlength c1)) (sz (vlength c2)))
    ;; a mirror: one axis negative
    (when (< (vdot (vcross c0 c1) c2) 0) (setf sx (- sx)))
    (values (vec3 (aref m 12) (aref m 13) (aref m 14))
            (%quat-from-basis (v/ c0 (if (zerop sx) 1 sx)) (v/ c1 (if (zerop sy) 1 sy)) (v/ c2 (if (zerop sz) 1 sz)))
            (vec3 sx sy sz))))

;;; ---- rays, boxes, planes, frusta ---------------------------------------------------------------------------------

(defstruct (ray (:constructor %make-ray (origin direction))) origin direction)
(defun make-ray (origin direction) (%make-ray (vcopy origin) (vnormalize direction)))
(defun ray-point (ray distance) (v+ (ray-origin ray) (v* (ray-direction ray) distance)))

(defstruct (aabb (:constructor %make-aabb (min max))) min max)
(defun make-aabb (min max) (%make-aabb (vcopy min) (vcopy max)))
(defun aabb-center (b) (v* (v+ (aabb-min b) (aabb-max b)) 0.5))
(defun aabb-extents (b) (v* (v- (aabb-max b) (aabb-min b)) 0.5))
(defun aabb-size (b) (v- (aabb-max b) (aabb-min b)))

(defun aabb-from-points (points)
  "The box around POINTS: a list of vec3s, or a flat single-float vector of x y z ... with STRIDE 3."
  (if (listp points)
      (let ((lo (vcopy (first points))) (hi (vcopy (first points))))
        (dolist (p (rest points)) (setf lo (vmin lo p) hi (vmax hi p)))
        (%make-aabb lo hi))
      (let ((lo (vec3 most-positive-single-float most-positive-single-float most-positive-single-float))
            (hi (vec3 most-negative-single-float most-negative-single-float most-negative-single-float)))
        (loop for i from 0 below (length points) by 3
              do (dotimes (k 3)
                   (setf (aref lo k) (min (aref lo k) (aref points (+ i k)))
                         (aref hi k) (max (aref hi k) (aref points (+ i k))))))
        (%make-aabb lo hi))))

(defun aabb-merge (a b)
  (cond ((null a) b) ((null b) a) (t (%make-aabb (vmin (aabb-min a) (aabb-min b)) (vmax (aabb-max a) (aabb-max b))))))

(defun aabb-expand (b amount)
  (let ((d (if (numberp amount) (vec3 amount amount amount) amount)))
    (%make-aabb (v- (aabb-min b) d) (v+ (aabb-max b) d))))

(defun aabb-transform (b m)
  "The world-aligned box around B moved by the matrix M (Arvo's method)."
  (declare (type vec m))
  (let ((lo (vec3 (aref m 12) (aref m 13) (aref m 14))) (hi (vec3 (aref m 12) (aref m 13) (aref m 14)))
        (bmin (aabb-min b)) (bmax (aabb-max b)))
    (declare (type vec lo hi bmin bmax))
    (dotimes (i 3)
      (dotimes (j 3)
        (let ((a (* (aref m (+ (* j 4) i)) (aref bmin j)))
              (c (* (aref m (+ (* j 4) i)) (aref bmax j))))
          (incf (aref lo i) (min a c))
          (incf (aref hi i) (max a c)))))
    (%make-aabb lo hi)))

(defun aabb-contains-p (b p)
  (dotimes (i 3 t) (unless (<= (aref (aabb-min b) i) (aref p i) (aref (aabb-max b) i)) (return nil))))

(defun aabb-overlap-p (a b)
  (dotimes (i 3 t)
    (when (or (> (aref (aabb-min a) i) (aref (aabb-max b) i)) (> (aref (aabb-min b) i) (aref (aabb-max a) i)))
      (return nil))))

(defun aabb-closest-point (b p) (vmax (aabb-min b) (vmin (aabb-max b) p)))

(defstruct (plane (:constructor %make-plane (normal d))) normal d)

(defun make-plane (normal point-or-d)
  "The plane with NORMAL through a point, or with N.x + D = 0 when POINT-OR-D is a number."
  (let ((n (vnormalize normal)))
    (%make-plane n (if (numberp point-or-d) (f point-or-d) (- (vdot n point-or-d))))))

(defun plane-from-points (a b c) (make-plane (vcross (v- b a) (v- c a)) a))
(defun plane-distance (plane p) "Signed: positive on the normal's side." (+ (vdot (plane-normal plane) p) (plane-d plane)))

(defun frustum-planes (view-projection)
  "The six planes (left right bottom top near far) bounding what VIEW-PROJECTION sees, normals inward; clip depth
   0..1."
  (let ((m view-projection))
    (flet ((row (r) (vec4 (aref m r) (aref m (+ 4 r)) (aref m (+ 8 r)) (aref m (+ 12 r))))
           (pl (v) (let ((l (vlength (vec3 (aref v 0) (aref v 1) (aref v 2)))))
                     (%make-plane (vec3 (/ (aref v 0) l) (/ (aref v 1) l) (/ (aref v 2) l)) (/ (aref v 3) l)))))
      (let ((r0 (row 0)) (r1 (row 1)) (r2 (row 2)) (r3 (row 3)))
        (list (pl (v+ r3 r0)) (pl (v- r3 r0)) (pl (v+ r3 r1)) (pl (v- r3 r1)) (pl r2) (pl (v- r3 r2)))))))

(defun frustum-aabb-p (planes box)
  "Whether BOX may be seen: NIL only when it is wholly outside one plane."
  (let ((hi (aabb-max box)) (lo (aabb-min box)))
    (declare (type vec hi lo))
    (dolist (p planes t)
      (let ((n (plane-normal p)))
        (declare (type vec n))
        ;; the box's corner farthest along the normal
        (when (< (+ (* (aref n 0) (if (>= (aref n 0) 0) (aref hi 0) (aref lo 0)))
                    (* (aref n 1) (if (>= (aref n 1) 0) (aref hi 1) (aref lo 1)))
                    (* (aref n 2) (if (>= (aref n 2) 0) (aref hi 2) (aref lo 2)))
                    (plane-d p))
                 0)
          (return nil))))))

(defun frustum-sphere-p (planes center radius)
  (dolist (p planes t) (when (< (plane-distance p center) (- radius)) (return nil))))

(defun ray-aabb (ray box &optional (max-distance most-positive-single-float))
  "The distance along RAY to where it enters BOX (0 if it starts inside), or NIL."
  (let ((tmin 0.0) (tmax (f max-distance)) (o (ray-origin ray)) (d (ray-direction ray)))
    (dotimes (i 3 tmin)
      (if (< (abs (aref d i)) 1e-12)
          (unless (<= (aref (aabb-min box) i) (aref o i) (aref (aabb-max box) i)) (return nil))
          (let* ((inv (/ 1.0 (aref d i)))
                 (t1 (* (- (aref (aabb-min box) i) (aref o i)) inv))
                 (t2 (* (- (aref (aabb-max box) i) (aref o i)) inv)))
            (when (> t1 t2) (rotatef t1 t2))
            (setf tmin (max tmin t1) tmax (min tmax t2))
            (when (> tmin tmax) (return nil)))))))

(defun ray-sphere (ray center radius)
  "The distance along RAY to the sphere's surface (0 if it starts inside), or NIL."
  (let* ((m (v- (ray-origin ray) center)) (b (vdot m (ray-direction ray))) (c (- (vdot m m) (* radius radius))))
    (cond ((<= c 0) 0.0)
          ((> b 0) nil)
          (t (let ((disc (- (* b b) c)))
               (and (>= disc 0) (f (- (- b) (sqrt disc)))))))))

(defun ray-plane (ray plane)
  "The distance along RAY to PLANE, or NIL if it runs parallel or away."
  (let ((den (vdot (plane-normal plane) (ray-direction ray))))
    (unless (< (abs den) 1e-12)
      (let ((d (/ (- (plane-distance plane (ray-origin ray))) den))) (and (>= d 0) (f d))))))

(defun ray-triangle (ray a b c &key two-sided)
  "Möller-Trumbore: (values distance u v) where RAY meets the triangle ABC (counter-clockwise from the front), or NIL."
  (let* ((e1 (v- b a)) (e2 (v- c a)) (p (vcross (ray-direction ray) e2)) (det (vdot e1 p)))
    (when (if two-sided (> (abs det) 1e-12) (> det 1e-12))
      (let* ((inv (/ 1.0 det)) (s (v- (ray-origin ray) a)) (u (* (vdot s p) inv)))
        (when (<= 0 u 1)
          (let* ((q (vcross s e1)) (v (* (vdot (ray-direction ray) q) inv)))
            (when (and (>= v 0) (<= (+ u v) 1))
              (let ((d (* (vdot e2 q) inv)))
                (when (> d 0) (values (f d) (f u) (f v)))))))))))

(defun closest-point-on-segment (p a b)
  "The point of the segment AB nearest P, and how far along it is (0..1)."
  (let* ((ab (v- b a)) (l (vlength-sq ab)) (u (if (< l 1e-12) 0.0 (clampf (/ (vdot (v- p a) ab) l) 0.0 1.0))))
    (values (v+ a (v* ab u)) u)))
