;;;; render.lisp -- cameras, lights and renderers, and the frame drawn through a BACKEND.
;;;;
;;;; The scene says what is there; RENDER-SCENE turns it into draws for a backend: each camera in DEPTH order, its
;;;; view and projection, the lights (four at most, nearest first, after the directional ones), then the renderers it
;;;; sees -- culled against its frustum and its CULLING-MASK -- the solid ones grouped by material and nearest first,
;;;; the see-through ones farthest first.  A backend is a few generic functions:
;;;;
;;;;   (backend-begin-frame b)                     -> (values width height) of what it draws into, or NIL to skip
;;;;   (backend-begin-camera b frame)              a FRAME: the camera's matrices, viewport, clear, lights, fog
;;;;   (backend-draw-mesh b mesh material model)   MODEL the object's world matrix
;;;;   (backend-draw-lines b points colour width model)   POINTS flat x y z pairs, WIDTH in pixels
;;;;   (backend-end-camera b)  (backend-end-frame b)
;;;;
;;;; Two come with stage: RASTER-BACKEND (raster.lisp), drawing on the CPU into an RGBA buffer -- for tests, for
;;;; machines with no GPU, for pictures of a scene -- and KILN-BACKEND (kiln/kiln.lisp), kiln's GPU: Metal, Direct3D,
;;;; WebGPU.  RECORDING-BACKEND here keeps the calls, for tests.

(in-package #:stage)

(defexport camera camera-fov camera-near camera-far camera-orthographic camera-ortho-size camera-clear
  camera-clear-color camera-depth camera-viewport camera-culling-mask camera-aspect
  camera-view-matrix camera-projection camera-view-projection main-camera screen-point-to-ray world-to-screen-point
  viewport-point-to-ray
  light light-kind light-color light-intensity light-range light-spot-angle
  renderer renderer-bounds renderer-visible-p mesh-renderer mesh-renderer-mesh mesh-renderer-material
  mesh-renderer-sorting-order line-renderer line-renderer-points line-renderer-color line-renderer-width
  line-renderer-loop line-renderer-world-space
  screen-width screen-height
  render-scene *render-eye* render-stats *render-stats* draw-line draw-ray draw-wire-box draw-wire-sphere *debug-lines*
  frame frame-view frame-projection frame-view-projection frame-eye frame-viewport frame-clear frame-clear-color
  frame-lights frame-ambient frame-fog frame-camera frame-width frame-height
  frame-light frame-light-kind frame-light-position frame-light-direction frame-light-color frame-light-range
  frame-light-spot-cos
  backend backend-begin-frame backend-begin-camera backend-draw-mesh backend-draw-lines backend-end-camera
  backend-end-frame backend-release recording-backend recording-backend-calls *max-lights*
  create-primitive)

;;; ---- cameras -----------------------------------------------------------------------------------------------------

(defcomponent camera ()
  ((fov (rad 60) :documentation "The vertical field of view, radians.")
   (near 0.1)
   (far 1000.0)
   (orthographic nil)
   (ortho-size 5.0 :documentation "Half the view's height in world units, when orthographic.")
   (clear :color :documentation ":COLOR (the colour and depth), :DEPTH (depth only, drawn over what is there), :NONE.")
   (clear-color nil :documentation "A vec3; NIL is the scene's.")
   (depth 0 :documentation "Cameras draw in increasing DEPTH, a later one over an earlier.")
   (viewport (vec4 0 0 1 1) :documentation "x y width height, 0..1 of the view, from its top left.")
   (culling-mask +everything+ :documentation "The layers it sees.")))

(defun camera-aspect (cam width height)
  (let ((vp (camera-viewport cam)))
    (/ (max 1.0 (* width (vz vp))) (max 1.0 (* height (vw vp))))))

(defun camera-view-matrix (cam)
  "World to the camera's space: its position and rotation undone (its scale ignored)."
  (mat4-inverse (mat4-trs (world-position cam) (world-rotation cam) (vec3 1 1 1))))

(defun camera-projection (cam aspect)
  (if (camera-orthographic cam)
      (let ((h (camera-ortho-size cam)))
        (mat4-orthographic (- (* h aspect)) (* h aspect) (- h) h (camera-near cam) (camera-far cam)))
      (mat4-perspective (camera-fov cam) aspect (camera-near cam) (camera-far cam))))

(defun camera-view-projection (cam aspect) (mat4* (camera-projection cam aspect) (camera-view-matrix cam)))

(defun main-camera (&optional (scene *scene*))
  "The camera tagged \"MainCamera\", or else the first live one."
  (let ((cams (remove-if-not #'%live-p (%renderables scene 'camera))))
    (or (find "MainCamera" cams :key #'tag :test #'equal) (first cams))))

(defun viewport-point-to-ray (cam u v aspect)
  "The ray from CAM through the point U V of its viewport (0..1, from the top left)."
  (let* ((inv (mat4-inverse (camera-view-projection cam aspect)))
         (x (- (* 2 u) 1)) (y (- 1 (* 2 v)))
         (near (mat4-point inv (vec3 x y 0))) (far (mat4-point inv (vec3 x y 1))))
    (make-ray near (v- far near))))

(defun screen-point-to-ray (cam x y width height)
  "The ray from CAM through the pixel X Y of a view WIDTH x HEIGHT (from its top left) -- for picking."
  (let ((vp (camera-viewport cam)))
    (viewport-point-to-ray cam
                           (/ (- (/ x width) (vx vp)) (vz vp))
                           (/ (- (/ y height) (vy vp)) (vw vp))
                           (camera-aspect cam width height))))

(defun world-to-screen-point (cam p width height)
  "Where the world point P lands in a view WIDTH x HEIGHT: (values x y depth), depth 0..1 if in front."
  (let* ((vp (camera-viewport cam))
         (c (mat4-point (camera-view-projection cam (camera-aspect cam width height)) p)))
    (values (* width (+ (vx vp) (* (vz vp) (* 0.5 (+ 1 (vx c))))))
            (* height (+ (vy vp) (* (vw vp) (* 0.5 (- 1 (vy c))))))
            (vz c))))

;;; ---- lights ------------------------------------------------------------------------------------------------------

(defvar *max-lights* 4 "Lights a frame takes, after the scene's ambient.")

(defcomponent light ()
  ((kind :directional :documentation ":DIRECTIONAL (shining along its forward), :POINT or :SPOT.")
   (color (vec3 1 1 1))
   (intensity 1.0)
   (range 10.0 :documentation "How far a point or spot light reaches.")
   (spot-angle (rad 30) :documentation "A spot light's whole cone, radians.")))

;;; ---- renderers ---------------------------------------------------------------------------------------------------

(defcomponent renderer ()
  ((sorting-order 0 :accessor renderer-sorting-order :documentation "Among the see-through, a higher one is drawn later.")))

(defcomponent mesh-renderer (renderer)
  ((mesh nil)
   (material nil :documentation "NIL draws with the default material.")
   (bounds-cache nil :transient t :accessor %bounds-cache)))

(defcomponent line-renderer (renderer)
  ((points '() :documentation "A list of vec3s, joined in order.")
   (color (vec4 1 1 1 1))
   (width 2.0 :documentation "In pixels.")
   (loop nil :documentation "Join the last point to the first.")
   (world-space t :documentation "Points in the world's space, or else in the object's.")))

(defun mesh-renderer-sorting-order (r) (renderer-sorting-order r))

(defgeneric renderer-bounds (renderer)
  (:documentation "The world box RENDERER covers, for culling; NIL never culls.")
  (:method ((r renderer)) nil)
  (:method ((r mesh-renderer))
    ;; remembered while the world matrix (a new object whenever the object moves) and the mesh's bounds (new
    ;; when it changes) are the same objects: still things, and a frame's second eye, cost no transform
    (let ((m (mesh-renderer-mesh r)))
      (and m (let ((wm (world-matrix r)) (mb (mesh-bounds m)) (c (%bounds-cache r)))
               (if (and c (eq (car c) wm) (eq (cadr c) mb))
                   (cddr c)
                   (let ((b (aabb-transform mb wm)))
                     (setf (%bounds-cache r) (list* wm mb b))
                     b))))))
  (:method ((r line-renderer))
    (let ((pts (line-renderer-points r)))
      (and pts (let ((b (aabb-from-points pts))) (if (line-renderer-world-space r) b (aabb-transform b (world-matrix r))))))))

(defun renderer-visible-p (r cam &optional (aspect 1.0))
  "Whether CAM sees R (its layer, and its bounds against the frustum)."
  (and (%live-p r)
       (logbitp (layer (game-object-of r)) (camera-culling-mask cam))
       (let ((b (renderer-bounds r)))
         (or (null b) (frustum-aabb-p (frustum-planes (camera-view-projection cam aspect)) b)))))

;;; THE REGISTRY: the scene keeps its cameras, lights and renderers by kind, told as they come and go (core.lisp)

(defun %registry (scene)
  (or (gethash :render-registry (scene-data scene))
      (setf (gethash :render-registry (scene-data scene)) (make-hash-table :test 'eq))))

(defun %renderables (scene kind) (gethash kind (%registry scene)))

(defun %kind-of (c)
  (typecase c (camera 'camera) (light 'light) (renderer 'renderer)))

(defmethod %component-added :after ((c component) scene)
  (let ((k (%kind-of c)))
    (when k (setf (gethash k (%registry scene)) (append (gethash k (%registry scene)) (list c))))))

(defmethod %component-removed :after ((c component) scene)
  (let ((k (%kind-of c)))
    (when k (setf (gethash k (%registry scene)) (remove c (gethash k (%registry scene)))))))

;;; ---- debug lines: drawn this frame (or for DURATION seconds) by every camera --------------------------------------

(defvar *debug-lines* '() "(points colour width until) to draw, until the scene's time passes UNTIL.")

(defun draw-line (a b &key (color (vec4 1 1 0 1)) (width 2.0) (duration 0))
  (push (list (list a b) (%color4 color) width (+ (if *scene* (scene-time) 0) duration)) *debug-lines*))

(defun draw-ray (origin direction &rest keys) (apply #'draw-line origin (v+ origin direction) keys))

(defun draw-wire-box (center size &rest keys &key rotation &allow-other-keys)
  (let* ((h (v* size 0.5)) (keys (progn (setf keys (copy-list keys)) (remf keys :rotation) keys))
         (corner (lambda (sx sy sz)
                   (let ((p (vec3 (* sx (vx h)) (* sy (vy h)) (* sz (vz h)))))
                     (v+ center (if rotation (quat-rotate rotation p) p))))))
    (dolist (e '(((-1 -1 -1) (1 -1 -1)) ((1 -1 -1) (1 1 -1)) ((1 1 -1) (-1 1 -1)) ((-1 1 -1) (-1 -1 -1))
                 ((-1 -1 1) (1 -1 1)) ((1 -1 1) (1 1 1)) ((1 1 1) (-1 1 1)) ((-1 1 1) (-1 -1 1))
                 ((-1 -1 -1) (-1 -1 1)) ((1 -1 -1) (1 -1 1)) ((1 1 -1) (1 1 1)) ((-1 1 -1) (-1 1 1))))
      (apply #'draw-line (apply corner (first e)) (apply corner (second e)) keys))))

(defun draw-wire-sphere (center radius &rest keys)
  (dolist (axes (list (list (vec3 1 0 0) (vec3 0 1 0)) (list (vec3 1 0 0) (vec3 0 0 1)) (list (vec3 0 1 0) (vec3 0 0 1))))
    (loop for k below 32
          do (flet ((pt (i) (let ((a (* 2 pi (/ i 32))))
                              (v+ center (v* (v+ (v* (first axes) (cos a)) (v* (second axes) (sin a))) radius)))))
               (apply #'draw-line (pt k) (pt (1+ k)) keys)))))

;;; ---- the backend protocol ----------------------------------------------------------------------------------------

(defclass backend () ())

(defgeneric backend-begin-frame (backend) (:documentation "(values width height), or NIL to draw nothing."))
(defgeneric backend-begin-camera (backend frame))
(defgeneric backend-draw-mesh (backend mesh material model))
(defgeneric backend-draw-lines (backend points color width model)
  (:documentation "POINTS a flat single-float vector of segments, x y z x y z a pair."))
(defgeneric backend-end-camera (backend) (:method ((b backend)) nil))
(defgeneric backend-end-frame (backend) (:method ((b backend)) nil))
(defgeneric backend-release (backend thing) (:documentation "THING (a mesh, a texture) will not be drawn again.")
  (:method ((b backend) thing) (declare (ignore thing)) nil))

(defstruct (frame-light (:conc-name frame-light-))
  kind position direction color range spot-cos)

(defstruct (frame (:conc-name frame-))
  camera width height view projection view-projection eye viewport clear clear-color lights ambient fog)

;;; ---- the frame ---------------------------------------------------------------------------------------------------

(defvar *render-stats* (list :cameras 0 :drawn 0 :culled 0) "What the last RENDER-SCENE did.")
(defun render-stats () *render-stats*)

(defun %viewport-matrix (vp)
  "Clip space squeezed into the viewport VP (x y w h, from the top left, 0..1): a camera drawing in part of the view."
  (let ((m (mat4-identity)) (x (vx vp)) (y (vy vp)) (w (vz vp)) (h (vw vp)))
    (unless (and (= x 0) (= y 0) (= w 1) (= h 1))
      ;; scaled to the viewport's size, moved to its centre: x -1 + 2(x + w/2), y 1 - 2(y + h/2)
      (setf (aref m 0) w (aref m 5) h
            (aref m 12) (- (* 2 (+ x (* 0.5 w))) 1)
            (aref m 13) (- 1 (* 2 (+ y (* 0.5 h))))))
    m))

(defun %frame-lights (scene eye)
  "The lights a frame takes: the directional ones, then the others nearest EYE first, *MAX-LIGHTS* in all."
  (let* ((lights (remove-if-not #'%live-p (%renderables scene 'light)))
         (dir (remove-if-not (lambda (l) (eq (light-kind l) :directional)) lights))
         (others (sort (remove-if (lambda (l) (eq (light-kind l) :directional)) lights) #'<
                       :key (lambda (l) (vdistance-sq (world-position l) eye)))))
    (loop for l in (append dir others) for i below *max-lights*
          collect (make-frame-light :kind (light-kind l)
                                    :position (world-position l)
                                    :direction (forward l)
                                    :color (v* (light-color l) (light-intensity l))
                                    :range (f (light-range l))
                                    :spot-cos (f (cos (/ (light-spot-angle l) 2)))))))

(defun %line-points (r)
  "A line renderer's points as segment pairs, a flat vector, in the space its model matrix leaves them."
  (let* ((pts (line-renderer-points r)) (pts (if (and (line-renderer-loop r) pts) (append pts (list (first pts))) pts))
         (n (max 0 (1- (length pts)))) (v (make-array (* 6 n) :element-type 'single-float)) (i 0))
    (loop for (a b) on pts while b
          do (replace v a :start1 i) (replace v b :start1 (+ i 3)) (incf i 6))
    v))

(defvar *screen* (cons 0 0) "The last frame's size in pixels (width . height), as RENDER-SCENE saw it.")
(defun screen-width () "The view's width in pixels, as last drawn (0 before the first frame)." (car *screen*))
(defun screen-height () "The view's height in pixels, as last drawn." (cdr *screen*))

(defvar *render-eye* nil
  "While bound, RENDER-SCENE draws one eye of a headset (xr.lisp): a plist, :CAMERA (whose clear, culling mask and
   layers it takes), :VIEW and :PROJECTION (matrices), :POSITION (the eye's, in the world); the whole view.")

(defvar *candidates* (list nil nil nil) "(scene frame entries): a headset frame's, shared by its eyes.")

(defun %candidates (scene cam)
  "CAM's renderers this frame, as (renderer material bounds . where): live, in its culling mask, with what culling
   and sorting read.  A headset's eyes see one frame from one camera: the second eye's are the first's."
  (let ((c *candidates*) (frame (scene-frame scene)))
    (if (and *render-eye* (eq (first c) scene) (eql (second c) frame) (eq (car (third c)) cam))
        (cdr (third c))
        (let ((entries
                (loop for r in (%renderables scene 'renderer)
                      when (and (%live-p r) (logbitp (layer (game-object-of r)) (camera-culling-mask cam)))
                        collect (let ((b (renderer-bounds r)))
                                  (list* r (if (typep r 'mesh-renderer) (or (mesh-renderer-material r) (default-material)))
                                         b (if b (aabb-center b) (world-position r)))))))
          (when *render-eye* (setf *candidates* (list scene frame (cons cam entries))))
          entries))))

(defun render-scene (backend &optional (scene *scene*))
  "Draw SCENE through BACKEND: every live camera, in DEPTH order (or *RENDER-EYE*'s).  Returns the stats
   (*RENDER-STATS*)."
  (let ((*scene* scene) (drawn 0) (culled 0) (ncams 0) (xr *render-eye*))
    (multiple-value-bind (width height) (backend-begin-frame backend)
      (when (and width height (plusp width) (plusp height))
        (setf (car *screen*) width (cdr *screen*) height)
        (let ((cams (if xr
                        (list (getf xr :camera))
                        (sort (remove-if-not #'%live-p (copy-list (%renderables scene 'camera))) #'< :key #'camera-depth)))
              (now (scene-time scene)))
          (setf *debug-lines* (remove-if (lambda (d) (< (fourth d) now)) *debug-lines*))
          (dolist (cam cams)
            (incf ncams)
            (let* ((aspect (camera-aspect cam width height))
                   (view (if xr (getf xr :view) (camera-view-matrix cam)))
                   (projection (if xr (getf xr :projection) (camera-projection cam aspect)))
                   (viewport (if xr (vec4 0 0 1 1) (camera-viewport cam)))
                   (proj (mat4* (%viewport-matrix viewport) projection))
                   (vp (mat4* proj view))
                   (planes (frustum-planes (mat4* projection view)))
                   (eye (if xr (getf xr :position) (world-position cam)))
                   (frame (make-frame :camera cam :width width :height height :view view :projection proj
                                      :view-projection vp :eye eye :viewport viewport
                                      :clear (camera-clear cam)
                                      :clear-color (or (camera-clear-color cam) (scene-clear-color scene))
                                      :lights (%frame-lights scene eye)
                                      :ambient (scene-ambient scene) :fog (scene-fog scene)))
                   (solid '()) (clear '()))
              (backend-begin-camera backend frame)
              (dolist (e (%candidates scene cam))
                (destructuring-bind (r mat b . pos) e
                  (if (and b (not (frustum-aabb-p planes b)))
                      (incf culled)
                      (let ((d (vdistance-sq pos eye)))
                        (if (and mat (not (material-transparent mat)))
                            (push (list r mat d) solid)
                            (push (list r mat d) clear))))))
              ;; solid: by material, then nearest first (fewer pixels shaded twice); see-through: by sorting order,
              ;; then farthest first
              (let ((order (make-hash-table :test 'eq)) (n 0))
                (dolist (e solid) (unless (gethash (second e) order) (setf (gethash (second e) order) (incf n))))
                (setf solid (sort solid (lambda (a b)
                                          (let ((ma (gethash (second a) order)) (mb (gethash (second b) order)))
                                            (if (= ma mb) (< (third a) (third b)) (< ma mb)))))))
              (setf clear (sort clear (lambda (a b)
                                        (let ((oa (renderer-sorting-order (first a))) (ob (renderer-sorting-order (first b))))
                                          (if (= oa ob) (> (third a) (third b)) (< oa ob))))))
              (dolist (e (append solid clear))
                (destructuring-bind (r mat d) e
                  (declare (ignore d))
                  (incf drawn)
                  (etypecase r
                    (mesh-renderer (when (mesh-renderer-mesh r)
                                     (backend-draw-mesh backend (mesh-renderer-mesh r) mat (world-matrix r))))
                    (line-renderer (backend-draw-lines backend (%line-points r) (%color4 (line-renderer-color r))
                                                       (line-renderer-width r)
                                                       (if (line-renderer-world-space r) (mat4-identity) (world-matrix r))))
                    (renderer (%draw-custom backend r frame)))))
              ;; the debug lines, over everything the camera drew
              (dolist (d *debug-lines*)
                (destructuring-bind (pts colour width until) d
                  (declare (ignore until))
                  (let ((v (make-array 6 :element-type 'single-float)))
                    (replace v (first pts)) (replace v (second pts) :start1 3)
                    (backend-draw-lines backend v colour width (mat4-identity)))))
              (backend-end-camera backend)))
          (backend-end-frame backend))))
    (setf *render-stats* (list :cameras ncams :drawn drawn :culled culled))))

(defgeneric %draw-custom (backend renderer frame)
  (:documentation "A renderer that is neither a mesh's nor a line's draws itself here (particles.lisp).")
  (:method (backend (r renderer) frame) (declare (ignore backend frame)) nil))

;;; ---- a game object with a primitive's mesh, Unity's GameObject.CreatePrimitive -------------------------------------

(defun create-primitive (kind &rest keys &key (material nil) (collider t) &allow-other-keys)
  "A game object named for KIND (:cube :sphere :plane :quad :cylinder :capsule :cone :torus) with its mesh, a
   renderer and -- when the physics is loaded and COLLIDER is true -- its collider.  Other KEYS go to
   MAKE-GAME-OBJECT."
  (let* ((keys (let ((k (copy-list keys))) (remf k :material) (remf k :collider) k))
         (name (string-capitalize (symbol-name kind)))
         (go (apply #'make-game-object name keys)))
    (add-component go 'mesh-renderer :mesh (find-asset (string-downcase (symbol-name kind)))
                                     :material (or material (default-material)))
    (when collider
      (let ((class (case kind
                     (:cube 'box-collider) (:sphere 'sphere-collider) ((:capsule :cylinder) 'capsule-collider)
                     (:plane 'plane-collider))))
        (when (and class (find-class class nil)) (add-component go class))))
    go))

;;; ---- the recording backend: draws nothing, keeps every call --------------------------------------------------------

(defclass recording-backend (backend)
  ((calls :initform '() :accessor %calls)
   (width :initarg :width :initform 640)
   (height :initarg :height :initform 480)))

(defun recording-backend-calls (b) (reverse (%calls b)))

(defmethod backend-begin-frame ((b recording-backend))
  (setf (%calls b) '())
  (push (list :frame) (%calls b))
  (values (slot-value b 'width) (slot-value b 'height)))
(defmethod backend-begin-camera ((b recording-backend) frame) (push (list :camera frame) (%calls b)))
(defmethod backend-draw-mesh ((b recording-backend) mesh material model) (push (list :mesh mesh material model) (%calls b)))
(defmethod backend-draw-lines ((b recording-backend) points color width model)
  (push (list :lines points color width model) (%calls b)))
(defmethod backend-end-camera ((b recording-backend)) (push (list :end-camera) (%calls b)))
(defmethod backend-end-frame ((b recording-backend)) (push (list :end-frame) (%calls b)))
