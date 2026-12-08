;;;; raster.lisp -- the software backend: a scene drawn on the CPU into an RGBA buffer.
;;;;
;;;; For tests (a picture's pixels can be checked), for machines with no GPU (a framebuffer from bare metal), and for
;;;; pictures of a scene.  It shades as the GPU backend's shaders do -- the same lights, specular, emission and fog
;;;; (SHADE below is their reference) -- so the two show the same scene:
;;;;
;;;;   (let ((b (make-raster-backend 320 240))) (render-scene b) (write-ppm b "scene.ppm"))
;;;;
;;;; Triangles are clipped against the near and far planes in clip space, scissored to the camera's viewport, filled
;;;; by edge functions with perspective-correct attributes, depth tested, culled and blended as their material says.

(in-package #:stage)

(defexport raster-backend make-raster-backend raster-width raster-height raster-pixels raster-depth raster-pixel
  write-ppm raster-clear shade-lit)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype floats () '(simple-array single-float (*)))

(defclass raster-backend (backend)
  ((width :initarg :width :reader raster-width)
   (height :initarg :height :reader raster-height)
   (pixels :reader raster-pixels :documentation "RGBA, a byte a channel, rows top first.")
   (depth :reader raster-depth :documentation "0 near .. 1 far, a single-float a pixel.")
   (frame :initform nil :accessor %rframe)
   (scissor :initform nil :accessor %scissor :documentation "x0 y0 x1 y1 in pixels, the camera's viewport.")
   (white :initform (solid-texture 255 255 255) :reader %white)))

(defun make-raster-backend (width height)
  (let ((b (make-instance 'raster-backend :width width :height height)))
    (setf (slot-value b 'pixels) (make-array (* 4 width height) :element-type '(unsigned-byte 8) :initial-element 0)
          (slot-value b 'depth) (make-array (* width height) :element-type 'single-float :initial-element 1.0))
    b))

(defun raster-pixel (b x y)
  "(values r g b a) at pixel X Y."
  (let ((i (* 4 (+ x (* y (raster-width b))))) (p (raster-pixels b)))
    (values (aref p i) (aref p (+ i 1)) (aref p (+ i 2)) (aref p (+ i 3)))))

(defun %byte (x) (max 0 (min 255 (round (* 255 x)))))

(defun raster-clear (b colour &key (x0 0) (y0 0) (x1 (raster-width b)) (y1 (raster-height b)) (depth t) (color t))
  (let ((p (raster-pixels b)) (d (raster-depth b)) (w (raster-width b))
        (r (%byte (vx colour))) (g (%byte (vy colour))) (bl (%byte (vz colour))))
    (loop for y from y0 below y1
          do (loop for x from x0 below x1
                   do (let ((i (+ x (* y w))))
                        (when color
                          (setf (aref p (* 4 i)) r (aref p (+ 1 (* 4 i))) g (aref p (+ 2 (* 4 i))) bl
                                (aref p (+ 3 (* 4 i))) 255))
                        (when depth (setf (aref d i) 1.0)))))))

(defun write-ppm (b path)
  "The picture as a binary PPM (P6) at PATH."
  (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (let ((header (format nil "P6~%~D ~D~%255~%" (raster-width b) (raster-height b))))
      (write-sequence (map '(vector (unsigned-byte 8)) #'char-code header) out))
    (let* ((p (raster-pixels b)) (n (* (raster-width b) (raster-height b)))
           (rgb (make-array (* 3 n) :element-type '(unsigned-byte 8))))
      (dotimes (i n) (setf (aref rgb (* 3 i)) (aref p (* 4 i)) (aref rgb (+ 1 (* 3 i))) (aref p (+ 1 (* 4 i)))
                           (aref rgb (+ 2 (* 3 i))) (aref p (+ 2 (* 4 i)))))
      (write-sequence rgb out)))
  path)

;;; ---- the protocol ------------------------------------------------------------------------------------------------

(defmethod backend-begin-frame ((b raster-backend)) (values (raster-width b) (raster-height b)))

(defmethod backend-begin-camera ((b raster-backend) frame)
  (setf (%rframe b) frame)
  (let* ((vp (frame-viewport frame)) (w (raster-width b)) (h (raster-height b))
         (x0 (max 0 (round (* w (vx vp))))) (y0 (max 0 (round (* h (vy vp)))))
         (x1 (min w (round (* w (+ (vx vp) (vz vp)))))) (y1 (min h (round (* h (+ (vy vp) (vw vp)))))))
    (setf (%scissor b) (list x0 y0 x1 y1))
    (case (frame-clear frame)
      (:color (raster-clear b (frame-clear-color frame) :x0 x0 :y0 y0 :x1 x1 :y1 y1))
      (:depth (raster-clear b (frame-clear-color frame) :x0 x0 :y0 y0 :x1 x1 :y1 y1 :color nil)))))

;;; ---- shading: the reference the GPU shaders follow ---------------------------------------------------------------

(defun %sample (tex u v)
  "TEX at U V (wrapped or clamped, nearest or bilinear): (values r g b a) in 0..1."
  (let* ((w (texture-width tex)) (h (texture-height tex)) (p (texture-rgba tex))
         (clamp (eq (texture-wrap tex) :clamp)))
    (declare (type octets p) (type fixnum w h))
    (flet ((texel (x y)
             (let* ((x (if clamp (max 0 (min (1- w) x)) (mod x w)))
                    (y (if clamp (max 0 (min (1- h) y)) (mod y h)))
                    (i (* 4 (+ x (* y w)))))
               (values (aref p i) (aref p (+ i 1)) (aref p (+ i 2)) (aref p (+ i 3))))))
      (if (eq (texture-filter tex) :nearest)
          (multiple-value-bind (r g b a) (texel (floor (* u w)) (floor (* v h)))
            (values (/ r 255.0) (/ g 255.0) (/ b 255.0) (/ a 255.0)))
          (let* ((fx (- (* u w) 0.5)) (fy (- (* v h) 0.5))
                 (x0 (floor fx)) (y0 (floor fy)) (tx (- fx x0)) (ty (- fy y0))
                 (r 0.0) (g 0.0) (bb 0.0) (a 0.0))
            (dolist (c (list (list x0 y0 (* (- 1 tx) (- 1 ty))) (list (1+ x0) y0 (* tx (- 1 ty)))
                             (list x0 (1+ y0) (* (- 1 tx) ty)) (list (1+ x0) (1+ y0) (* tx ty))))
              (multiple-value-bind (cr cg cb ca) (texel (first c) (second c))
                (let ((k (third c))) (incf r (* k cr)) (incf g (* k cg)) (incf bb (* k cb)) (incf a (* k ca)))))
            (values (/ r 255.0) (/ g 255.0) (/ bb 255.0) (/ a 255.0)))))))

(defun %specular-power (x shininess)
  "X (a cosine) to the SHININESS: 0 where that is below any colour's resolution -- not underflowing, which a Lisp
   may signal (Modus does)."
  (if (or (<= x 0) (< (* shininess (log x)) -30)) 0.0 (expt x shininess)))

(defun shade-lit (frame material world normal base-r base-g base-b)
  "The lit colour (values r g b) of a surface at WORLD facing NORMAL (unit) whose albedo is BASE: ambient, each
   light's diffuse and Blinn-Phong specular, emission, then fog.  The GPU shaders compute the same."
  (let* ((eye (frame-eye frame)) (amb (frame-ambient frame))
         (vdir (vnormalize (v- eye world)))
         (r (* (vx amb) base-r)) (g (* (vy amb) base-g)) (b (* (vz amb) base-b))
         (spec-k (material-specular material)) (shin (material-shininess material)))
    (dolist (l (frame-lights frame))
      (let ((ldir nil) (atten 1.0))
        (if (eq (frame-light-kind l) :directional)
            (setf ldir (vneg (frame-light-direction l)))
            (let* ((d (v- (frame-light-position l) world)) (dist (vlength d)))
              (setf ldir (if (> dist 1e-6) (v/ d dist) (vec3 0 1 0))
                    atten (let ((a (clampf (- 1 (/ dist (frame-light-range l))) 0.0 1.0))) (* a a)))
              (when (eq (frame-light-kind l) :spot)
                (let ((c (frame-light-spot-cos l)))
                  (setf atten (* atten (smoothstep c (+ c (* 0.2 (- 1 c))) (vdot (vneg ldir) (frame-light-direction l)))))))))
        (let ((ndl (max 0.0 (vdot normal ldir))))
          (when (and (> ndl 0) (> atten 0))
            (let* ((h (vnormalize (v+ ldir vdir)))
                   (spec (* spec-k (%specular-power (vdot normal h) shin)))
                   (c (frame-light-color l)))
              (incf r (* atten (vx c) (+ (* base-r ndl) spec)))
              (incf g (* atten (vy c) (+ (* base-g ndl) spec)))
              (incf b (* atten (vz c) (+ (* base-b ndl) spec))))))))
    (let ((e (material-emission material)))
      (incf r (vx e)) (incf g (vy e)) (incf b (vz e)))
    (%fogged frame world r g b)))

(defun %fogged (frame world r g b)
  (let ((fog (frame-fog frame)))
    (if (null fog)
        (values r g b)
        (destructuring-bind (start end colour) fog
          (let ((k (clampf (/ (- (vdistance world (frame-eye frame)) start) (max 1e-6 (- end start))) 0.0 1.0)))
            (values (lerpf r (vx colour) k) (lerpf g (vy colour) k) (lerpf b (vz colour) k)))))))

;;; ---- triangles ---------------------------------------------------------------------------------------------------

;; A vertex on its way through: clip x y z w, world x y z, normal x y z, u v, and (particles) r g b a -- 16 floats

(defconstant +rv+ 16)

(defun %lerp-vertex (a b u)
  (let ((v (make-array +rv+ :element-type 'single-float)))
    (dotimes (i +rv+ v) (setf (aref v i) (+ (aref a i) (* u (- (aref b i) (aref a i))))))))

(defun %clip-polygon (poly)
  "POLY (a list of vertices) clipped to 0 <= z <= w, the near and far planes in clip space."
  (flet ((clip (poly dist)
           (let ((out '()))
             (loop for (a . rest) on poly
                   for b = (if rest (first rest) (first poly))
                   do (let ((da (funcall dist a)) (db (funcall dist b)))
                        (when (>= da 0) (push a out))
                        (when (< (* da db) 0) (push (%lerp-vertex a b (/ da (- da db))) out))))
             (nreverse out))))
    (let ((p (clip poly (lambda (v) (- (aref v 2) (* 1e-6 (aref v 3)))))))
      (and p (clip p (lambda (v) (- (aref v 3) (aref v 2))))))))

(defun %raster-triangle (b v0 v1 v2 cull pixel-fn &optional (test-depth t))
  "Fill the clipped, projected triangle (screen vertices: sx sy sz invw then the attributes), calling PIXEL-FN with
   (index depth attributes front-p) for each pixel that passes the depth test (it writes the depth if it shades)."
  (let* ((w (raster-width b)) (depth (raster-depth b)))
    (declare (type floats depth) (type fixnum w))
    (destructuring-bind (sx0 sy0 sx1 sy1) (%scissor b)
      (let* ((x0 (aref v0 0)) (y0 (aref v0 1)) (x1 (aref v1 0)) (y1 (aref v1 1)) (x2 (aref v2 0)) (y2 (aref v2 1))
             (area (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0))))
             (front (< area 0)))                               ; counter-clockwise in clip space is clockwise here
        (when (or (< (abs area) 1e-12)
                  (and (eq cull :back) (not front))
                  (and (eq cull :front) front))
          (return-from %raster-triangle nil))
        (let ((minx (max sx0 (floor (min x0 x1 x2)))) (maxx (min (1- sx1) (ceiling (max x0 x1 x2))))
              (miny (max sy0 (floor (min y0 y1 y2)))) (maxy (min (1- sy1) (ceiling (max y0 y1 y2))))
              (inv-area (/ 1.0 area))
              (attrs (make-array +rv+ :element-type 'single-float :initial-element 0.0)))
          (loop for py from miny to maxy
                do (loop for px from minx to maxx
                         do (let* ((cx (+ px 0.5)) (cy (+ py 0.5))
                                   (e0 (* inv-area (- (* (- x2 x1) (- cy y1)) (* (- y2 y1) (- cx x1)))))
                                   (e1 (* inv-area (- (* (- x0 x2) (- cy y2)) (* (- y0 y2) (- cx x2)))))
                                   (e2 (- 1.0 e0 e1)))
                              (when (and (>= e0 0) (>= e1 0) (>= e2 0))
                                (let* ((z (+ (* e0 (aref v0 2)) (* e1 (aref v1 2)) (* e2 (aref v2 2))))
                                       (i (+ px (* py w))))
                                  (when (or (not test-depth) (<= z (aref depth i)))
                                    ;; perspective-correct: weights by 1/w
                                    (let* ((p0 (* e0 (aref v0 3))) (p1 (* e1 (aref v1 3))) (p2 (* e2 (aref v2 3)))
                                           (k (/ 1.0 (+ p0 p1 p2))))
                                      (loop for a from 4 below (+ 4 +rv+ -4)
                                            do (setf (aref attrs (- a 4))
                                                     (* k (+ (* p0 (aref v0 a)) (* p1 (aref v1 a)) (* p2 (aref v2 a)))))))
                                    (funcall pixel-fn i z attrs front))))))))))))

(defun %project (b v)
  "A clip-space vertex to the screen: sx sy z 1/w, then its attributes (world, normal, uv, colour)."
  (let* ((w (aref v 3)) (iw (/ 1.0 w)) (out (make-array (+ 4 (- +rv+ 4)) :element-type 'single-float)))
    (setf (aref out 0) (* (raster-width b) (+ 0.5 (* 0.5 (aref v 0) iw)))
          (aref out 1) (* (raster-height b) (- 0.5 (* 0.5 (aref v 1) iw)))
          (aref out 2) (* (aref v 2) iw)
          (aref out 3) iw)
    (replace out v :start1 4 :start2 4)
    out))

(defun %blend-pixel (b i r g bl a material)
  (let ((p (raster-pixels b)) (o (* 4 i)))
    (declare (type octets p))
    (flet ((put (k c) (setf (aref p (+ o k)) (%byte c))))
      (cond ((not (material-transparent material)) (put 0 r) (put 1 g) (put 2 bl) (setf (aref p (+ o 3)) 255))
            ((eq (material-blend material) :additive)
             (put 0 (+ (/ (aref p o) 255.0) (* a r))) (put 1 (+ (/ (aref p (+ o 1)) 255.0) (* a g)))
             (put 2 (+ (/ (aref p (+ o 2)) 255.0) (* a bl))))
            (t (put 0 (lerpf (/ (aref p o) 255.0) r a)) (put 1 (lerpf (/ (aref p (+ o 1)) 255.0) g a))
               (put 2 (lerpf (/ (aref p (+ o 2)) 255.0) bl a)))))))

(defmethod backend-draw-mesh ((b raster-backend) mesh material model)
  (let* ((frame (%rframe b)) (mvp (mat4* (frame-view-projection frame) model))
         (nm (mat4-transpose (mat4-inverse model)))
         (verts (mesh-vertices mesh)) (ix (mesh-indices mesh)) (n (mesh-vertex-count mesh))
         (shader (material-shader material))
         (tex (or (material-texture material) (%white b)))
         (col (material-color material)) (tiling (material-tiling material)) (offset (material-offset material))
         (depth (raster-depth b))
         (write-depth (and (eq (material-depth material) :test-and-write) (not (material-transparent material))))
         (test-depth (not (eq (material-depth material) :none)))
         (two-sided (eq (material-cull material) :none))
         (clip (make-array n)))
    (declare (type floats verts depth))
    ;; each vertex to clip space, with its world position, normal and uv
    (dotimes (i n)
      (let* ((o (* i +vertex-floats+))
             (p (vec3 (aref verts o) (aref verts (+ o 1)) (aref verts (+ o 2))))
             (v (make-array +rv+ :element-type 'single-float :initial-element 0.0))
             (x (vx p)) (y (vy p)) (z (vz p)))
        (dotimes (r 4)
          (setf (aref v r) (+ (* (aref mvp r) x) (* (aref mvp (+ 4 r)) y) (* (aref mvp (+ 8 r)) z) (aref mvp (+ 12 r)))))
        (let ((wp (mat4-point model p))
              (wn (mat4-direction nm (vec3 (aref verts (+ o 3)) (aref verts (+ o 4)) (aref verts (+ o 5))))))
          (replace v wp :start1 4) (replace v wn :start1 7))
        (setf (aref v 10) (+ (vx offset) (* (vx tiling) (aref verts (+ o 6))))
              (aref v 11) (+ (vy offset) (* (vy tiling) (aref verts (+ o 7)))))
        (when (eq shader :particle)
          ;; a particle's colour rides in its normal, its alpha in its u (see particles.lisp)
          (let ((u (aref verts (+ o 6))))
            (setf (aref v 12) (aref verts (+ o 3)) (aref v 13) (aref verts (+ o 4)) (aref v 14) (aref verts (+ o 5))
                  (aref v 15) (/ (float (floor u 2) 1.0) 255.0)
                  (aref v 10) (- u (* 2 (floor u 2))))))
        (setf (aref clip i) v)))
    (flet ((pixel (i z attrs front)
             (let* ((u (aref attrs 6)) (vv (aref attrs 7)))
               (multiple-value-bind (tr tg tb ta) (%sample tex u vv)
                 (let ((r (* tr (vx col))) (g (* tg (vy col))) (bl (* tb (vz col))) (a (* ta (vw col))))
                   (case shader
                     (:lit (let* ((nrm (vnormalize (vec3 (aref attrs 3) (aref attrs 4) (aref attrs 5))))
                                  (nrm (if (and two-sided (not front)) (vneg nrm) nrm)))
                             (multiple-value-setq (r g bl)
                               (shade-lit frame material (vec3 (aref attrs 0) (aref attrs 1) (aref attrs 2)) nrm r g bl))))
                     (:particle (setf r (* r (aref attrs 8)) g (* g (aref attrs 9)) bl (* bl (aref attrs 10))
                                      a (* a (aref attrs 11))))
                     (t (let ((e (material-emission material)))
                          (incf r (vx e)) (incf g (vy e)) (incf bl (vz e)))
                        (multiple-value-setq (r g bl)
                          (%fogged frame (vec3 (aref attrs 0) (aref attrs 1) (aref attrs 2)) r g bl))))
                   (unless (and (material-transparent material) (<= a 0.0))
                     (%blend-pixel b i r g bl (min 1.0 a) material)
                     (when write-depth (setf (aref depth i) z))))))))
      (loop for t0 from 0 below (- (length ix) 2) by 3
            do (let ((poly (%clip-polygon (list (aref clip (aref ix t0)) (aref clip (aref ix (+ t0 1)))
                                                (aref clip (aref ix (+ t0 2)))))))
                 (when (>= (length poly) 3)
                   (let ((pv (mapcar (lambda (v) (%project b v)) poly)))
                     (loop for (q r) on (rest pv) while r
                           do (%raster-triangle b (first pv) q r (material-cull material) #'pixel test-depth)))))))))

(defmethod backend-draw-lines ((b raster-backend) points color width model)
  "Each segment a quad WIDTH pixels wide, as the GPU's line shader widens them; unlit, depth tested."
  (let* ((frame (%rframe b)) (mvp (mat4* (frame-view-projection frame) model))
         (r (vx color)) (g (vy color)) (bl (vz color)) (a (vw color))
         (mat (load-time-value (make-material :shader :unlit :transparent t)))
         (depth (raster-depth b)) (half (/ width 2.0)))
    (flet ((clip (i)
             (let ((v (make-array +rv+ :element-type 'single-float :initial-element 0.0))
                   (x (aref points i)) (y (aref points (+ i 1))) (z (aref points (+ i 2))))
               (dotimes (k 4)
                 (setf (aref v k) (+ (* (aref mvp k) x) (* (aref mvp (+ 4 k)) y) (* (aref mvp (+ 8 k)) z) (aref mvp (+ 12 k)))))
               v)))
      (loop for i from 0 below (- (length points) 5) by 6
            do (let ((seg (%clip-polygon (list (clip i) (clip (+ i 3))))))
                 ;; a segment clips as a two-point polygon: the visible part's ends
                 (when (>= (length seg) 2)
                   (let* ((p (%project b (first seg))) (q (%project b (car (last seg))))
                          (dx (- (aref q 0) (aref p 0))) (dy (- (aref q 1) (aref p 1)))
                          (len (sqrt (+ (* dx dx) (* dy dy)))))
                     (when (> len 1e-6)
                       (let ((nx (* half (/ (- dy) len))) (ny (* half (/ dx len))))
                         (flet ((corner (v sx)
                                  (let ((c (copy-seq v)))
                                    (incf (aref c 0) (* sx nx)) (incf (aref c 1) (* sx ny)) c)))
                           (let ((p0 (corner p -1)) (p1 (corner p 1)) (q0 (corner q -1)) (q1 (corner q 1)))
                             (dolist (tri (list (list p0 q0 q1) (list p0 q1 p1)))
                               (%raster-triangle b (first tri) (second tri) (third tri) :none
                                                 (lambda (idx z attrs front)
                                                   (declare (ignore attrs front))
                                                   (%blend-pixel b idx r g bl a mat)
                                                   (setf (aref depth idx) z)))))))))))))))
