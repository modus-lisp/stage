;;;; mesh.lisp -- what is drawn: meshes, textures and materials, and the primitives (cube, sphere, plane ...).
;;;;
;;;; A MESH keeps its vertices interleaved as a GPU reads them: position (3), normal (3), uv (2) -- eight single-
;;;; floats a vertex -- and its triangles as 32-bit indices, counter-clockwise seen from the front.  Change the arrays
;;;; and call MESH-CHANGED (the backend uploads it again); its bounds are kept for culling and the physics.
;;;;
;;;; A TEXTURE is RGBA, a byte a channel, rows top first.  A MATERIAL says how a surface is shaded: its SHADER
;;;; (:LIT, :UNLIT, or a custom one a backend knows), colour, texture, emission and the render state -- see-through
;;;; (TRANSPARENT), which faces are culled, whether depth is written.

(in-package #:stage)

(defexport mesh make-mesh mesh-p mesh-vertices mesh-indices mesh-bounds mesh-name mesh-version mesh-changed
  mesh-vertex-count mesh-index-count mesh-position mesh-normal mesh-uv mesh-positions mesh-triangles
  recalculate-normals recalculate-bounds +vertex-floats+ combine-meshes
  cube-mesh plane-mesh quad-mesh sphere-mesh cylinder-mesh cone-mesh capsule-mesh torus-mesh
  texture make-texture texture-p texture-rgba texture-width texture-height texture-filter texture-wrap
  texture-name texture-version texture-changed texture-from-function texture-pixel checker-texture solid-texture
  material make-material material-p material-shader material-color material-texture material-emission
  material-specular material-shininess material-transparent material-cull material-depth material-tiling
  material-offset material-name material-params material-copy material-version material-changed material-blend
  default-material register-builtin-assets)

(defconstant +vertex-floats+ 8 "Floats a vertex: position 3, normal 3, uv 2.")

;;; ---- meshes ------------------------------------------------------------------------------------------------------

(defclass mesh ()
  ((name :initarg :name :initform nil :accessor mesh-name)
   (vertices :initarg :vertices :accessor mesh-vertices :type (simple-array single-float (*)))
   (indices :initarg :indices :accessor mesh-indices :type (simple-array (unsigned-byte 32) (*)))
   (bounds :initform nil :accessor %mesh-bounds)
   (version :initform 0 :accessor mesh-version :documentation "Counts the changes, so a backend knows to upload.")))

(defun mesh-p (x) (typep x 'mesh))

(defmethod print-object ((m mesh) stream)
  (print-unreadable-object (m stream :type t)
    (format stream "~@[~S ~]~D vertices, ~D triangles" (mesh-name m) (mesh-vertex-count m) (floor (mesh-index-count m) 3))))

(defun %u32 (list-or-vector)
  (let ((v (make-array (length list-or-vector) :element-type '(unsigned-byte 32))))
    (replace v list-or-vector) v))

(defun %floats (seq)
  (if (typep seq '(simple-array single-float (*)))
      seq
      (let ((v (make-array (length seq) :element-type 'single-float)))
        (let ((i 0)) (map nil (lambda (x) (setf (aref v i) (f x)) (incf i)) seq))
        v)))

(defun make-mesh (&key vertices positions normals uvs indices name)
  "A mesh from interleaved VERTICES (8 floats a vertex), or from POSITIONS (3 a vertex), NORMALS (3, made from the
   faces if missing) and UVS (2, zero if missing); INDICES three a triangle (0 1 2 ... if missing)."
  (let* ((verts (if vertices
                    (%floats vertices)
                    (let* ((p (%floats positions)) (n (floor (length p) 3))
                           (nm (and normals (%floats normals))) (uv (and uvs (%floats uvs)))
                           (v (make-array (* n +vertex-floats+) :element-type 'single-float :initial-element 0.0)))
                      (dotimes (i n v)
                        (let ((o (* i +vertex-floats+)))
                          (dotimes (k 3) (setf (aref v (+ o k)) (aref p (+ (* i 3) k))))
                          (when nm (dotimes (k 3) (setf (aref v (+ o 3 k)) (aref nm (+ (* i 3) k)))))
                          (when uv (dotimes (k 2) (setf (aref v (+ o 6 k)) (aref uv (+ (* i 2) k))))))))))
         (count (floor (length verts) +vertex-floats+))
         (m (make-instance 'mesh :name name :vertices verts
                                 :indices (%u32 (or indices (loop for i below count collect i))))))
    (when (and (not vertices) (not normals)) (recalculate-normals m))
    m))

(defun mesh-vertex-count (m) (floor (length (mesh-vertices m)) +vertex-floats+))
(defun mesh-index-count (m) (length (mesh-indices m)))

(defun mesh-position (m i)
  (let ((v (mesh-vertices m)) (o (* i +vertex-floats+))) (vec3 (aref v o) (aref v (+ o 1)) (aref v (+ o 2)))))
(defun mesh-normal (m i)
  (let ((v (mesh-vertices m)) (o (* i +vertex-floats+))) (vec3 (aref v (+ o 3)) (aref v (+ o 4)) (aref v (+ o 5)))))
(defun mesh-uv (m i)
  (let ((v (mesh-vertices m)) (o (* i +vertex-floats+))) (vec2 (aref v (+ o 6)) (aref v (+ o 7)))))

(defun mesh-positions (m)
  "The positions alone: a flat single-float vector, 3 a vertex."
  (let* ((n (mesh-vertex-count m)) (out (make-array (* 3 n) :element-type 'single-float)) (v (mesh-vertices m)))
    (dotimes (i n out) (dotimes (k 3) (setf (aref out (+ (* 3 i) k)) (aref v (+ (* i +vertex-floats+) k)))))))

(defun mesh-triangles (m)
  "Each triangle as a list of three vec3s."
  (let ((ix (mesh-indices m)))
    (loop for i from 0 below (- (length ix) 2) by 3
          collect (list (mesh-position m (aref ix i)) (mesh-position m (aref ix (+ i 1))) (mesh-position m (aref ix (+ i 2)))))))

(defun mesh-changed (m)
  "Say M's arrays were changed: its bounds are made again and the backend uploads it."
  (setf (%mesh-bounds m) nil)
  (incf (mesh-version m))
  m)

(defun recalculate-bounds (m) (setf (%mesh-bounds m) nil) (mesh-bounds m))

(defun mesh-bounds (m)
  (or (%mesh-bounds m)
      (setf (%mesh-bounds m)
            (if (zerop (mesh-vertex-count m))
                (make-aabb (vec3) (vec3))
                (let ((lo (vec3 most-positive-single-float most-positive-single-float most-positive-single-float))
                      (hi (vec3 most-negative-single-float most-negative-single-float most-negative-single-float))
                      (v (mesh-vertices m)))
                  (loop for o from 0 below (length v) by +vertex-floats+
                        do (dotimes (k 3)
                             (setf (aref lo k) (min (aref lo k) (aref v (+ o k)))
                                   (aref hi k) (max (aref hi k) (aref v (+ o k))))))
                  (%make-aabb lo hi))))))

(defun recalculate-normals (m)
  "Each vertex's normal the (area-weighted) sum of its triangles' -- smooth where triangles share vertices."
  (let* ((v (mesh-vertices m)) (ix (mesh-indices m)) (n (mesh-vertex-count m))
         (acc (make-array (* 3 n) :element-type 'single-float :initial-element 0.0)))
    (loop for i from 0 below (- (length ix) 2) by 3
          do (let* ((a (aref ix i)) (b (aref ix (+ i 1))) (c (aref ix (+ i 2)))
                    (fa (vcross (v- (mesh-position m b) (mesh-position m a)) (v- (mesh-position m c) (mesh-position m a)))))
               (dolist (k (list a b c)) (dotimes (j 3) (incf (aref acc (+ (* 3 k) j)) (aref fa j))))))
    (dotimes (i n)
      (let ((nv (vnormalize (vec3 (aref acc (* 3 i)) (aref acc (+ 1 (* 3 i))) (aref acc (+ 2 (* 3 i)))))))
        (dotimes (j 3) (setf (aref v (+ (* i +vertex-floats+) 3 j)) (aref nv j)))))
    (mesh-changed m)))

(defun combine-meshes (parts &key name)
  "One mesh of PARTS, each a mesh or (mesh . matrix) moved by the matrix."
  (let ((verts '()) (indices '()) (base 0))
    (dolist (p parts)
      (let* ((m (if (consp p) (car p) p)) (mat (if (consp p) (cdr p) nil)) (v (mesh-vertices m)))
        (dotimes (i (mesh-vertex-count m))
          (let* ((o (* i +vertex-floats+))
                 (pos (vec3 (aref v o) (aref v (+ o 1)) (aref v (+ o 2))))
                 (nrm (vec3 (aref v (+ o 3)) (aref v (+ o 4)) (aref v (+ o 5))))
                 (pos (if mat (mat4-point mat pos) pos))
                 (nrm (if mat (vnormalize (mat4-direction (mat4-transpose (mat4-inverse mat)) nrm)) nrm)))
            (push (list pos nrm (aref v (+ o 6)) (aref v (+ o 7))) verts)))
        (loop for i across (mesh-indices m) do (push (+ base i) indices))
        (incf base (mesh-vertex-count m))))
    (let ((out (make-array (* +vertex-floats+ base) :element-type 'single-float)) (i 0))
      (dolist (vx (nreverse verts))
        (destructuring-bind (p n u w) vx
          (replace out p :start1 i) (replace out n :start1 (+ i 3))
          (setf (aref out (+ i 6)) u (aref out (+ i 7)) w)
          (incf i +vertex-floats+)))
      (make-mesh :vertices out :indices (nreverse indices) :name name))))

;;; ---- primitives: unit-sized, centred, Unity's sizes --------------------------------------------------------------

(defun %builder ()
  "A vertex list and an index list, and functions to add to them."
  (let ((verts (make-array 0 :element-type 'single-float :adjustable t :fill-pointer t))
        (indices (make-array 0 :element-type '(unsigned-byte 32) :adjustable t :fill-pointer t)))
    (values (lambda (p n u v)
              (dolist (x (list (vx p) (vy p) (vz p) (vx n) (vy n) (vz n) u v)) (vector-push-extend (f x) verts))
              (1- (floor (fill-pointer verts) +vertex-floats+)))
            (lambda (a b c) (vector-push-extend a indices) (vector-push-extend b indices) (vector-push-extend c indices))
            (lambda (name) (make-mesh :vertices (coerce verts '(simple-array single-float (*)))
                                      :indices (coerce indices '(simple-array (unsigned-byte 32) (*))) :name name)))))

(defun cube-mesh (&optional (size 1.0))
  "A cube SIZE across: four vertices a face, each face its own normal and the whole texture."
  (multiple-value-bind (vert tri done) (%builder)
    (dolist (face '(((1 0 0) (0 0 -1) (0 1 0)) ((-1 0 0) (0 0 1) (0 1 0))
                    ((0 1 0) (1 0 0) (0 0 -1)) ((0 -1 0) (1 0 0) (0 0 1))
                    ((0 0 1) (1 0 0) (0 1 0)) ((0 0 -1) (-1 0 0) (0 1 0))))
      (destructuring-bind (n u v) (mapcar (lambda (l) (apply #'vec3 l)) face)
        (let ((ids (loop for (su sv tu tv) in '((-1 -1 0 1) (1 -1 1 1) (1 1 1 0) (-1 1 0 0))
                         collect (funcall vert (v* (v+ n (v* u su) (v* v sv)) (* 0.5 size)) n tu tv))))
          (destructuring-bind (a b c d) ids (funcall tri a b c) (funcall tri a c d)))))
    (funcall done "cube")))

(defun plane-mesh (&key (size 10.0) (divisions 10) (tiles 1.0))
  "A square SIZE across on y = 0, facing up, in DIVISIONS x DIVISIONS squares; its texture repeated TILES times."
  (multiple-value-bind (vert tri done) (%builder)
    (let ((n divisions) (h (/ size 2.0)))
      (dotimes (j (1+ n))
        (dotimes (i (1+ n))
          (funcall vert (vec3 (- (* size (/ i n)) h) 0 (- (* size (/ j n)) h)) (vec3 0 1 0)
                   (* tiles (/ i n)) (* tiles (/ j n)))))
      (dotimes (j n)
        (dotimes (i n)
          (let* ((a (+ i (* j (1+ n)))) (b (1+ a)) (c (+ a n 1)) (d (+ c 1)))
            ;; seen from above (+Y), a -> c -> b runs counter-clockwise
            (funcall tri a c b) (funcall tri b c d)))))
    (funcall done "plane")))

(defun quad-mesh (&optional (size 1.0))
  "A square SIZE across in the XY plane, facing +Z (toward a camera at the default)."
  (let ((h (/ size 2.0)))
    (make-mesh :positions (list (- h) (- h) 0  h (- h) 0  h h 0  (- h) h 0)
               :normals '(0 0 1 0 0 1 0 0 1 0 0 1)
               :uvs '(0 1 1 1 1 0 0 0)
               :indices '(0 1 2 0 2 3) :name "quad")))

(defun sphere-mesh (&key (radius 0.5) (segments 32) (rings 16))
  "A UV sphere: SEGMENTS around, RINGS from pole to pole."
  (multiple-value-bind (vert tri done) (%builder)
    (dotimes (r (1+ rings))
      (let* ((phi (* pi (/ r rings))) (y (cos phi)) (s (sin phi)))
        (dotimes (k (1+ segments))
          (let* ((th (* 2 pi (/ k segments))) (n (vec3 (* s (sin th)) y (* s (cos th)))))
            (funcall vert (v* n radius) n (/ k segments) (/ r rings))))))
    (dotimes (r rings)
      (dotimes (k segments)
        (let* ((a (+ k (* r (1+ segments)))) (b (+ a segments 1)))
          (unless (= r 0) (funcall tri a b (1+ a)))
          (unless (= r (1- rings)) (funcall tri (1+ a) b (1+ b))))))
    (funcall done "sphere")))

(defun %lathe (profile segments name)
  "A solid of revolution about +Y: PROFILE a list of (radius y normal-r normal-y v) from bottom to top, with flat
   caps where it starts or ends off the axis."
  (multiple-value-bind (vert tri done) (%builder)
    (let ((rows '()))
      (dolist (p profile)
        (destructuring-bind (rad y nr ny v) p
          (push (loop for k to segments
                      collect (let* ((th (* 2 pi (/ k segments))) (s (sin th)) (c (cos th)))
                                (funcall vert (vec3 (* rad s) y (* rad c)) (vnormalize (vec3 (* nr s) ny (* nr c)))
                                         (/ k segments) v)))
                rows)))
      (setf rows (nreverse rows))
      (loop for (lo hi) on rows while hi
            do (loop for (a a2) on lo for (b b2) on hi while a2
                     do (funcall tri a a2 b2) (funcall tri a b2 b)))
      (flet ((cap (p up)
               (destructuring-bind (rad y &rest r) p
                 (declare (ignore r))
                 (when (> rad 0)
                   (let* ((n (vec3 0 (if up 1 -1) 0)) (c (funcall vert (vec3 0 y 0) n 0.5 0.5))
                          (ring (loop for k to segments
                                      collect (let ((th (* 2 pi (/ k segments))))
                                                (funcall vert (vec3 (* rad (sin th)) y (* rad (cos th))) n
                                                         (+ 0.5 (* 0.5 (sin th))) (+ 0.5 (* 0.5 (cos th))))))))
                     (loop for (a b) on ring while b do (if up (funcall tri c a b) (funcall tri c b a))))))))
        (cap (first profile) nil)
        (cap (car (last profile)) t)))
    (funcall done name)))

(defun cylinder-mesh (&key (radius 0.5) (height 2.0) (segments 32))
  (let ((h (/ height 2.0)))
    (%lathe (list (list radius (- h) 1 0 1) (list radius h 1 0 0)) segments "cylinder")))

(defun cone-mesh (&key (radius 0.5) (height 1.0) (segments 32))
  "A cone on y = -HEIGHT/2, its point at +HEIGHT/2."
  (let* ((h (/ height 2.0)) (slope (/ radius height)))
    (%lathe (list (list radius (- h) 1 slope 1) (list 0.0 h 1 slope 0)) segments "cone")))

(defun capsule-mesh (&key (radius 0.5) (height 2.0) (segments 32) (rings 8))
  "Unity's capsule: HEIGHT end to end along Y, hemispheres of RADIUS at each end."
  (let* ((half (max 0.0 (- (/ height 2.0) radius))) (profile '()))
    (dotimes (r (1+ rings))                                      ; the bottom hemisphere, pole up to the equator
      (let* ((phi (* (/ pi 2) (/ r rings))) (s (sin phi)) (c (cos phi)))
        (push (list (* radius s) (- (- half) (* radius c)) s (- c) (- 1 (* 0.5 (/ r rings)))) profile)))
    (dotimes (r (1+ rings))                                      ; the top, equator up to the pole
      (let* ((phi (* (/ pi 2) (/ r rings))) (s (cos phi)) (c (sin phi)))
        (push (list (* radius s) (+ half (* radius c)) s c (- 0.5 (* 0.5 (/ r rings)))) profile)))
    (%lathe (nreverse profile) segments "capsule")))

(defun torus-mesh (&key (radius 0.5) (tube 0.2) (segments 32) (sides 16))
  "A ring about +Y: RADIUS to the tube's middle, TUBE the tube's own radius."
  (multiple-value-bind (vert tri done) (%builder)
    (dotimes (i (1+ segments))
      (let* ((u (* 2 pi (/ i segments))) (cu (cos u)) (su (sin u)))
        (dotimes (j (1+ sides))
          (let* ((v (* 2 pi (/ j sides))) (cv (cos v)) (sv (sin v))
                 (n (vec3 (* cv su) sv (* cv cu))))
            (funcall vert (vec3 (* (+ radius (* tube cv)) su) (* tube sv) (* (+ radius (* tube cv)) cu)) n
                     (/ i segments) (/ j sides))))))
    (dotimes (i segments)
      (dotimes (j sides)
        (let* ((a (+ j (* i (1+ sides)))) (b (+ a sides 1)))
          (funcall tri a b (1+ a)) (funcall tri (1+ a) b (1+ b)))))
    (funcall done "torus")))

;;; ---- textures ----------------------------------------------------------------------------------------------------

(defclass texture ()
  ((name :initarg :name :initform nil :accessor texture-name)
   (rgba :initarg :rgba :accessor texture-rgba)
   (width :initarg :width :accessor texture-width)
   (height :initarg :height :accessor texture-height)
   (filter :initarg :filter :initform :linear :accessor texture-filter :documentation ":LINEAR or :NEAREST.")
   (wrap :initarg :wrap :initform :repeat :accessor texture-wrap :documentation ":REPEAT or :CLAMP.")
   (version :initform 0 :accessor texture-version)))

(defun texture-p (x) (typep x 'texture))

(defmethod print-object ((tx texture) stream)
  (print-unreadable-object (tx stream :type t)
    (format stream "~@[~S ~]~Dx~D" (texture-name tx) (texture-width tx) (texture-height tx))))

(defun make-texture (width height &key rgba (filter :linear) (wrap :repeat) name)
  "A WIDTH x HEIGHT texture of RGBA (4 bytes a pixel, rows top first), transparent black if not given."
  (make-instance 'texture :width width :height height :filter filter :wrap wrap :name name
                          :rgba (if rgba
                                    (coerce rgba '(simple-array (unsigned-byte 8) (*)))
                                    (make-array (* 4 width height) :element-type '(unsigned-byte 8) :initial-element 0))))

(defun texture-changed (tx) (incf (texture-version tx)) tx)

(defun texture-pixel (tx x y)
  "(values r g b a) at X Y."
  (let ((i (* 4 (+ x (* y (texture-width tx))))) (p (texture-rgba tx)))
    (values (aref p i) (aref p (+ i 1)) (aref p (+ i 2)) (aref p (+ i 3)))))

(defun (setf texture-pixel) (rgba tx x y)
  (let ((i (* 4 (+ x (* y (texture-width tx))))) (p (texture-rgba tx)))
    (loop for k below 4 for c in (append (coerce rgba 'list) '(255 255 255 255)) do (setf (aref p (+ i k)) c))
    rgba))

(defun texture-from-function (width height fn &rest args)
  "A texture whose pixel at X Y is (FN x y): (values r g b) or (values r g b a), 0..255."
  (let ((tx (apply #'make-texture width height args)) )
    (let ((p (texture-rgba tx)))
      (dotimes (y height tx)
        (dotimes (x width)
          (multiple-value-bind (r g b a) (funcall fn x y)
            (let ((i (* 4 (+ x (* y width)))))
              (setf (aref p i) r (aref p (+ i 1)) g (aref p (+ i 2)) b (aref p (+ i 3)) (or a 255)))))))))

(defun checker-texture (&key (size 256) (squares 8) (a '(200 200 200)) (b '(90 90 90)))
  (let ((cell (max 1 (floor size squares))))
    (texture-from-function size size
                           (lambda (x y) (values-list (if (oddp (+ (floor x cell) (floor y cell))) b a)))
                           :name "checker")))

(defun solid-texture (r g b &optional (a 255))
  (texture-from-function 1 1 (lambda (x y) (declare (ignore x y)) (values r g b a)) :name "solid"))

;;; ---- materials ---------------------------------------------------------------------------------------------------

(defclass material ()
  ((name :initarg :name :initform nil :accessor material-name)
   (shader :initarg :shader :initform :lit :accessor material-shader
           :documentation ":LIT (diffuse and specular from the scene's lights), :UNLIT (colour times texture), or a
                           custom shader's name, which the backend is told of (DEFINE-SHADER).")
   (color :initarg :color :initform (vec4 1 1 1 1) :accessor material-color :documentation "RGBA, linear 0..1.")
   (texture :initarg :texture :initform nil :accessor material-texture)
   (emission :initarg :emission :initform (vec3 0 0 0) :accessor material-emission
             :documentation "Light of its own, added after lighting; past 1 is HDR.")
   (specular :initarg :specular :initform 0.25 :accessor material-specular)
   (shininess :initarg :shininess :initform 32.0 :accessor material-shininess)
   (transparent :initarg :transparent :initform nil :accessor material-transparent
                :documentation "Drawn after the solid things, farthest first, without writing depth.")
   (blend :initarg :blend :initform :alpha :accessor material-blend :documentation ":ALPHA or :ADDITIVE.")
   (cull :initarg :cull :initform :back :accessor material-cull :documentation ":BACK, :FRONT or :NONE.")
   (depth :initarg :depth :initform :test-and-write :accessor material-depth
          :documentation ":TEST-AND-WRITE, :TEST or :NONE.")
   (tiling :initarg :tiling :initform (vec2 1 1) :accessor material-tiling)
   (offset :initarg :offset :initform (vec2 0 0) :accessor material-offset)
   (params :initarg :params :initform '() :accessor material-params :documentation "A custom shader's own, a plist.")
   (version :initform 0 :accessor material-version)))

(defun material-p (x) (typep x 'material))

(defmethod print-object ((m material) stream)
  (print-unreadable-object (m stream :type t) (format stream "~@[~S ~]~(~A~)" (material-name m) (material-shader m))))

(defun %color4 (c)
  (cond ((null c) (vec4 1 1 1 1))
        ((integerp c) (vec4 (/ (ldb (byte 8 16) c) 255.0) (/ (ldb (byte 8 8) c) 255.0) (/ (ldb (byte 8 0) c) 255.0) 1))
        ((= (length c) 3) (vec4 (elt c 0) (elt c 1) (elt c 2) 1))
        (t (vec4 (elt c 0) (elt c 1) (elt c 2) (elt c 3)))))

(defun make-material (&rest initargs &key color emission &allow-other-keys)
  "A material; COLOR may be #xRRGGBB, (r g b) or (r g b a) in 0..1, as may EMISSION's (r g b)."
  (let ((args (copy-list initargs)))
    (remf args :color) (remf args :emission)
    (apply #'make-instance 'material
           :color (%color4 color)
           :emission (if emission (let ((c (%color4 emission))) (vec3 (vx c) (vy c) (vz c))) (vec3 0 0 0))
           args)))

(defun material-copy (m)
  "A material like M, its own to change."
  (let ((c (make-instance 'material)))
    (dolist (s '(name shader texture specular shininess transparent blend cull depth params) c)
      (setf (slot-value c s) (slot-value m s)))
    (setf (material-color c) (vcopy (material-color m)) (material-emission c) (vcopy (material-emission m))
          (material-tiling c) (vcopy (material-tiling m)) (material-offset c) (vcopy (material-offset m)))
    c))

(defun material-changed (m) (incf (material-version m)) m)

(defmethod copy-field ((m material)) m)
(defmethod copy-field ((m mesh)) m)
(defmethod copy-field ((tx texture)) tx)

(defvar *default-material* nil)
(defun default-material ()
  (or *default-material* (setf *default-material* (make-material :name "default" :color '(0.85 0.85 0.85)))))

(defun register-builtin-assets ()
  "The primitives and the default material under their names (\"cube\", \"sphere\" ...), as saved scenes name them."
  (register-asset "cube" (cube-mesh))
  (register-asset "sphere" (sphere-mesh))
  (register-asset "plane" (plane-mesh))
  (register-asset "quad" (quad-mesh))
  (register-asset "cylinder" (cylinder-mesh))
  (register-asset "capsule" (capsule-mesh))
  (register-asset "cone" (cone-mesh))
  (register-asset "torus" (torus-mesh))
  (register-asset "default" (default-material))
  t)

(register-builtin-assets)
