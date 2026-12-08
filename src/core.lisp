;;;; core.lisp -- scenes, game objects, transforms, components and the frame: Unity's object model in Lisp.
;;;;
;;;;   a SCENE holds GAME-OBJECTs; each has a TRANSFORM (where it is, under its parent) and COMPONENTs, whose
;;;;   generic functions the frame calls: AWAKE when added, START before its first update, then each frame UPDATE,
;;;;   at a fixed rate FIXED-UPDATE (and the physics after it), then LATE-UPDATE; ON-ENABLE / ON-DISABLE as it or
;;;;   its object turns on and off, ON-DESTROY at the end of the frame it was destroyed in.
;;;;
;;;;   (defcomponent spinner () ((speed 1.0)))                    a component with a field, saved with the scene
;;;;   (defmethod update ((s spinner))
;;;;     (rotate (transform s) (vec3 0 (* (spinner-speed s) (delta-time)) 0)))
;;;;   (let ((cube (make-game-object "Cube" :position (vec3 0 1 0))))
;;;;     (add-component cube 'spinner :speed 2.0))
;;;;   (scene-step *scene* 1/60)                                  one frame (the app loop calls it, app.lisp)
;;;;
;;;; Nothing here draws or collides: render.lisp and physics.lisp hang their work on the frame through *FIXED-STEP-
;;;; HOOKS* and the components they define.  Everything works with no window, so scenes are tested on any Lisp.

(in-package #:stage)

(defexport scene make-scene *scene* scene-name scene-roots scene-objects scene-time scene-frame scene-step
  scene-data scene-ambient scene-fog scene-clear-color scene-physics with-scene find-object find-objects-with-tag
  find-object-with-tag find-objects-of-type find-object-of-type destroy-scene
  game-object make-game-object game-object-p name tag layer active-self active-p set-active transform
  game-object-of components scene-of destroy destroyed-p instantiate
  transform-parent set-parent children child-count find-child local-position local-rotation local-scale world-position
  world-rotation lossy-scale local-matrix world-matrix world-to-local forward right up translate rotate rotate-around
  look-at transform-point transform-direction inverse-transform-point inverse-transform-direction local-euler
  euler root-of descendants walk-objects
  component component-p enabled add-component get-component get-components get-component-in-children
  get-components-in-children get-component-in-parent remove-component require-component
  awake start update fixed-update late-update on-enable on-disable on-destroy on-collision-enter on-collision-stay
  on-collision-exit on-trigger-enter on-trigger-stay on-trigger-exit
  defcomponent component-fields field-value
  delta-time unscaled-delta-time fixed-delta-time time-since-start unscaled-time frame-count time-scale
  *fixed-step-hooks* *frame-hooks* *late-frame-hooks* *max-delta-time*
  send-message broadcast-message subscribe unsubscribe publish
  layer-index layer-name layer-mask define-layer +everything+)

;;; ---- the scene ---------------------------------------------------------------------------------------------------

(defvar *scene* nil "The scene being stepped, and where new game objects go.")
(defvar *structure-epoch* 0
  "Counts every change to an object's components or a transform's parent: a lookup that walks them (a collider's
   rigidbody) caches its answer against this.")

(defstruct (clock (:conc-name clock-))
  (delta 0.0) (unscaled-delta 0.0) (fixed-delta (/ 1.0 50)) (time 0.0) (unscaled 0.0) (fixed-time 0.0)
  (frame 0) (scale 1.0) (accumulator 0.0) (in-fixed nil))

(defclass scene ()
  ((name :initarg :name :initform "Scene" :accessor scene-name)
   (roots :initform '() :accessor scene-roots :documentation "The objects with no parent, in order.")
   (objects :initform (make-hash-table :test 'eq) :accessor %scene-objects)
   (clock :initform (make-clock) :reader scene-clock)
   ;; the frame's lists: each component that has a method for the hook, kept in the order added
   (to-start :initform '() :accessor %to-start)
   (updaters :initform (make-array 0 :adjustable t :fill-pointer t) :accessor %updaters)
   (fixed-updaters :initform (make-array 0 :adjustable t :fill-pointer t) :accessor %fixed-updaters)
   (late-updaters :initform (make-array 0 :adjustable t :fill-pointer t) :accessor %late-updaters)
   (doomed :initform '() :accessor %doomed :documentation "Destroyed this frame: gone at its end.")
   (routines :initform '() :accessor %routines)
   (subscriptions :initform (make-hash-table :test 'equal) :accessor %subscriptions)
   ;; what the other parts keep here: the physics world (physics.lisp), the render settings (render.lisp)
   (physics :initform nil :accessor scene-physics)
   (ambient :initarg :ambient :initform (vec3 0.25 0.27 0.32) :accessor scene-ambient)
   (fog :initarg :fog :initform nil :accessor scene-fog :documentation "NIL, or (start end colour-vec3).")
   (clear-color :initarg :clear-color :initform (vec3 0.11 0.16 0.24) :accessor scene-clear-color)
   (data :initform (make-hash-table :test 'eq) :accessor scene-data :documentation "Anything else, by key.")))

(defun make-scene (&optional (name "Scene") &rest initargs)
  "A new empty scene, made the current one (*SCENE*)."
  (setf *scene* (apply #'make-instance 'scene :name name initargs)))

(defmacro with-scene ((scene) &body body)
  `(let ((*scene* ,scene)) ,@body))

(defmethod print-object ((s scene) stream)
  (print-unreadable-object (s stream :type t) (format stream "~S, ~D objects" (scene-name s) (hash-table-count (%scene-objects s)))))

(defun scene-objects (&optional (scene *scene*))
  "Every game object in SCENE, parents before children."
  (let ((out '())) (walk-objects (lambda (o) (push o out)) scene) (nreverse out)))

(defun scene-time (&optional (scene *scene*)) (clock-time (scene-clock scene)))
(defun scene-frame (&optional (scene *scene*)) (clock-frame (scene-clock scene)))

;;; TIME, Unity's: the frame's delta (scaled, and inside FIXED-UPDATE the fixed step), the time since the scene began

(defvar *max-delta-time* 0.1 "A frame longer than this (a pause, a breakpoint) counts as this long.")

(defun %clock () (scene-clock *scene*))
(defun delta-time () (let ((c (%clock))) (if (clock-in-fixed c) (clock-fixed-delta c) (clock-delta c))))
(defun unscaled-delta-time () (clock-unscaled-delta (%clock)))
(defun fixed-delta-time () (clock-fixed-delta (%clock)))
(defun (setf fixed-delta-time) (dt) (setf (clock-fixed-delta (%clock)) (f dt)))
(defun time-since-start () (let ((c (%clock))) (if (clock-in-fixed c) (clock-fixed-time c) (clock-time c))))
(defun unscaled-time () (clock-unscaled (%clock)))
(defun frame-count () (clock-frame (%clock)))
(defun time-scale () (clock-scale (%clock)))
(defun (setf time-scale) (s) (setf (clock-scale (%clock)) (f (max 0 s))))

;;; ---- layers: 32, by name -----------------------------------------------------------------------------------------

(defvar *layers* (let ((v (make-array 32 :initial-element nil)))
                   (setf (aref v 0) "Default" (aref v 1) "TransparentFX" (aref v 2) "Ignore Raycast" (aref v 4) "Water"
                         (aref v 5) "UI")
                   v))
(defconstant +everything+ #xFFFFFFFF)

(defun define-layer (index name) (setf (aref *layers* index) name) index)
(defun layer-index (name) (or (position name *layers* :test #'equal) (error "no layer named ~S" name)))
(defun layer-name (index) (aref *layers* index))
(defun layer-mask (&rest names-or-indices)
  "A mask of the layers named (or numbered)."
  (let ((m 0))
    (dolist (n names-or-indices m) (setf m (logior m (ash 1 (if (integerp n) n (layer-index n))))))))

;;; ---- components --------------------------------------------------------------------------------------------------

(defclass component ()
  ((game-object :initform nil :accessor game-object-of)
   (enabled :initarg :enabled :initform t :reader enabled)
   (started :initform nil :accessor %started)
   (awoken :initform nil :accessor %awoken)
   (seen-live :initform nil :accessor %seen-live :documentation "Whether it was last told ON-ENABLE (not ON-DISABLE).")
   (destroyed :initform nil :accessor %component-destroyed)))

(defun component-p (x) (typep x 'component))

(defmethod print-object ((c component) stream)
  (print-unreadable-object (c stream :type t)
    (format stream "on ~S" (and (game-object-of c) (name (game-object-of c))))))

(defgeneric awake (component) (:documentation "Once, when added (or when its object is first active).")
  (:method ((c component)) nil))
(defgeneric start (component) (:documentation "Once, before its first UPDATE.") (:method ((c component)) nil))
(defgeneric update (component) (:documentation "Each frame.") (:method ((c component)) nil))
(defgeneric fixed-update (component) (:documentation "Each fixed step, before the physics.")
  (:method ((c component)) nil))
(defgeneric late-update (component) (:documentation "Each frame, after every UPDATE (cameras follow here).")
  (:method ((c component)) nil))
(defgeneric on-enable (component) (:method ((c component)) nil))
(defgeneric on-disable (component) (:method ((c component)) nil))
(defgeneric on-destroy (component) (:method ((c component)) nil))
;; the physics calls these (physics.lisp): a COLLISION for the solid ones, the other COLLIDER for triggers
(defgeneric on-collision-enter (component collision) (:method ((c component) x) (declare (ignore x)) nil))
(defgeneric on-collision-stay (component collision) (:method ((c component) x) (declare (ignore x)) nil))
(defgeneric on-collision-exit (component collision) (:method ((c component) x) (declare (ignore x)) nil))
(defgeneric on-trigger-enter (component other) (:method ((c component) x) (declare (ignore x)) nil))
(defgeneric on-trigger-stay (component other) (:method ((c component) x) (declare (ignore x)) nil))
(defgeneric on-trigger-exit (component other) (:method ((c component) x) (declare (ignore x)) nil))

(defun %has-method-p (gf component)
  "Whether COMPONENT's class does more for GF than the default: only those are called each frame."
  (> (length (compute-applicable-methods gf (list component))) 1))

;;; DEFCOMPONENT: a component class whose FIELDS (Unity's serialized fields) have initargs, accessors and defaults,
;;; are copied by INSTANTIATE and saved with the scene.
;;;
;;;   (defcomponent mover (supers...) ((speed 2.0) (target nil :type game-object)) (:requires rigidbody))
;;;
;;; makes the class MOVER, initargs :SPEED and :TARGET, accessors MOVER-SPEED and MOVER-TARGET (or :ACCESSOR name),
;;; and adding a MOVER adds a RIGIDBODY first if there is none.  A field given as (name default :transient t) is
;;; neither copied nor saved -- state made at run time.

(defgeneric component-fields (component)
  (:documentation "The names of COMPONENT's saved fields, its superclasses' first.")
  (:method ((c t)) '()))

(defgeneric %component-requires (component) (:method ((c t)) '()))

(defun field-value (component field) (slot-value component field))
(defun (setf field-value) (value component field) (setf (slot-value component field) value))

(defmacro defcomponent (name supers fields &rest options)
  (let* ((supers (or supers '(component)))
         (requires (rest (assoc :requires options)))
         (doc (second (assoc :documentation options)))
         (saved '())
         (slots (loop for spec in fields
                      collect (destructuring-bind (fname &optional default &key accessor transient documentation)
                                  (if (consp spec) spec (list spec))
                                (unless transient (push fname saved))
                                `(,fname :initarg ,(intern (symbol-name fname) :keyword)
                                         :initform ,default
                                         :accessor ,(or accessor (intern (format nil "~A-~A" name fname)))
                                         ,@(when documentation `(:documentation ,documentation)))))))
    `(progn
       (defclass ,name ,supers ,slots ,@(when doc `((:documentation ,doc))))
       (defmethod component-fields ((c ,name))
         (remove-duplicates (append (call-next-method) ',(reverse saved)) :from-end t))
       ,@(when requires
           `((defmethod %component-requires ((c ,name)) (append ',requires (call-next-method)))))
       ',name)))

;;; ---- game objects ------------------------------------------------------------------------------------------------

(defclass game-object ()
  ((name :initarg :name :initform "GameObject" :accessor name)
   (tag :initarg :tag :initform nil :accessor tag)
   (layer :initarg :layer :initform 0 :accessor layer)
   (active :initarg :active :initform t :reader active-self)
   (scene :initform nil :accessor scene-of)
   (transform :initform nil :reader transform)
   (components :initform '() :accessor components :documentation "In the order added, the transform first.")
   (destroyed :initform nil :accessor destroyed-p)))

(defun game-object-p (x) (typep x 'game-object))

(defmethod print-object ((o game-object) stream)
  (print-unreadable-object (o stream :type t) (format stream "~S~:[~; (destroyed)~]" (name o) (destroyed-p o))))

;;; ---- the transform -----------------------------------------------------------------------------------------------

(defclass transform (component)
  ((local-position :initform (vec3) :reader local-position :reader %lpos)   ; the % readers: one method each
   (local-rotation :initform (quat-identity) :reader local-rotation :reader %lrot)
   (local-scale :initform (vec3 1 1 1) :reader local-scale :reader %lscale)
   (parent :initform nil :reader transform-parent :reader %parent)   ; %PARENT: one method, a plain slot read
   (children :initform '() :accessor %children)
   (local-matrix :initform nil :accessor %local-matrix)
   (world-matrix :initform nil :accessor %world-matrix)
   (world-inverse :initform nil :accessor %world-inverse)
   (version :initform 0 :accessor transform-version
            :documentation "Counts every change to where this is in the world (the renderer and physics watch it).")))

(defmethod transform ((c component)) (transform (game-object-of c)))
(defmethod (setf components) :after (new (go game-object)) (declare (ignore new)) (incf *structure-epoch*))
(defmethod transform ((tr transform)) tr)
(defmethod game-object-of ((go game-object)) go)
(defmethod name ((c component)) (name (game-object-of c)))
(defmethod tag ((c component)) (tag (game-object-of c)))

(defun %touch (tr)
  "TR and everything under it have moved: their cached matrices are stale."
  (setf (%world-matrix tr) nil (%world-inverse tr) nil)
  (incf (transform-version tr))
  (dolist (c (%children tr)) (%touch c)))

;; through TRANSFORM's dispatch, not TYPEP: on Modus a class TYPEP is a few hundred ns, a cached dispatch tens
(defun %tr (x) (transform x))

(defun (setf local-position) (v x)
  (let ((tr (%tr x))) (setf (slot-value tr 'local-position) (vcopy v) (%local-matrix tr) nil) (%touch tr) v))
(defun (setf local-rotation) (q x)
  (let ((tr (%tr x))) (setf (slot-value tr 'local-rotation) (quat-normalize q) (%local-matrix tr) nil) (%touch tr) q))
(defun (setf local-scale) (v x)
  (let ((tr (%tr x)))
    (setf (slot-value tr 'local-scale) (if (numberp v) (vec3 v v v) (vcopy v)) (%local-matrix tr) nil)
    (%touch tr) v))

(defmethod local-position ((x t)) (local-position (%tr x)))
(defmethod local-rotation ((x t)) (local-rotation (%tr x)))
(defmethod local-scale ((x t)) (local-scale (%tr x)))
(defmethod transform-parent ((x t)) (transform-parent (%tr x)))

(defun local-matrix (x)
  (let ((tr (%tr x)))
    (or (%local-matrix tr)
        (setf (%local-matrix tr) (mat4-trs (%lpos tr) (%lrot tr) (%lscale tr))))))

(defun world-matrix (x)
  "Local to world: the parent's world matrix times the local one, cached until either changes."
  (let ((tr (%tr x)))
    (or (%world-matrix tr)
        (setf (%world-matrix tr)
              (if (%parent tr) (mat4* (world-matrix (%parent tr)) (local-matrix tr)) (local-matrix tr))))))

(defun world-to-local (x)
  (let ((tr (%tr x))) (or (%world-inverse tr) (setf (%world-inverse tr) (mat4-inverse (world-matrix tr))))))

(defun world-position (x)
  "Where X (an object, a component, a transform) is in the world."
  (let ((m (world-matrix x))) (declare (type vec m)) (%vec (aref m 12) (aref m 13) (aref m 14))))

(defun (setf world-position) (p x)
  (let ((tr (%tr x)))
    (setf (local-position tr) (if (%parent tr) (mat4-point (world-to-local (%parent tr)) p) p))
    p))

(defun world-rotation (x)
  "X's rotation in the world (its parents' and its own)."
  (let ((tr (%tr x)))
    (if (%parent tr) (%quat-normalize (quat* (world-rotation (%parent tr)) (%lrot tr))) (vcopy (%lrot tr)))))

(defun (setf world-rotation) (q x)
  (let ((tr (%tr x)))
    (setf (local-rotation tr) (if (%parent tr) (quat* (quat-inverse (world-rotation (%parent tr))) q) q))
    q))

(defun lossy-scale (x)
  "X's scale in the world, as near as a vector can say it (exact without rotated non-uniform parents)."
  (let ((m (world-matrix x)))
    (declare (type vec m))
    (flet ((len (i) (sqrt (+ (* (aref m i) (aref m i)) (* (aref m (+ i 1)) (aref m (+ i 1))) (* (aref m (+ i 2)) (aref m (+ i 2)))))))
      (vec3 (len 0) (len 4) (len 8)))))

(defun local-euler (x) (multiple-value-list (quat-to-euler (local-rotation x))))
(defun (setf local-euler) (xyz x) (setf (local-rotation x) (apply #'quat-euler (coerce xyz 'list))) xyz)
(defun euler (x) (multiple-value-list (quat-to-euler (world-rotation x))))
(defun (setf euler) (xyz x) (setf (world-rotation x) (apply #'quat-euler (coerce xyz 'list))) xyz)

(defun forward (x) "X's -Z in the world." (vnormalize (quat-rotate (world-rotation x) (vec3 0 0 -1))))
(defun right (x) "X's +X in the world." (vnormalize (quat-rotate (world-rotation x) (vec3 1 0 0))))
(defun up (x) "X's +Y in the world." (vnormalize (quat-rotate (world-rotation x) (vec3 0 1 0))))

(defun transform-point (x p) (mat4-point (world-matrix x) p))
(defun transform-direction (x d) "D turned (not scaled) from X's space to the world's." (quat-rotate (world-rotation x) d))
(defun inverse-transform-point (x p) (mat4-point (world-to-local x) p))
(defun inverse-transform-direction (x d) (quat-rotate (quat-inverse (world-rotation x)) d))

(defun translate (x delta &key (space :self))
  "Move X by DELTA, in its own axes (:SELF) or the world's (:WORLD)."
  (let ((d (if (eq space :self) (transform-direction x delta) delta)))
    (setf (world-position x) (v+ (world-position x) d))))

(defun rotate (x euler-or-axis &optional angle &key (space :self))
  "Turn X by euler angles (a vec3: x, y, z radians) or about an axis by ANGLE, in its own axes or the world's."
  (let ((q (if angle (quat-axis-angle euler-or-axis angle)
               (quat-euler (vx euler-or-axis) (vy euler-or-axis) (vz euler-or-axis)))))
    (if (eq space :self)
        (setf (local-rotation x) (quat* (local-rotation x) q))
        (setf (world-rotation x) (quat* q (world-rotation x))))))

(defun rotate-around (x point axis angle)
  "Turn X about the world line through POINT along AXIS, moving it as well as turning it."
  (let ((q (quat-axis-angle axis angle)))
    (setf (world-position x) (v+ point (quat-rotate q (v- (world-position x) point)))
          (world-rotation x) (quat* q (world-rotation x)))))

(defun look-at (x target &optional (world-up (vec3 0 1 0)))
  "Turn X so its forward points at TARGET (a point, or something with a position)."
  (let* ((p (if (vec3-p target) target (world-position target))) (d (v- p (world-position x))))
    (when (> (vlength-sq d) 1e-12) (setf (world-rotation x) (quat-look-rotation d world-up)))))

;;; THE HIERARCHY

(defun set-parent (x parent &key (keep-world t))
  "Put X under PARENT (or at the top, NIL), keeping where it is in the world unless KEEP-WORLD is NIL."
  (let* ((tr (%tr x)) (pt (and parent (%tr parent)))
         (wp (and keep-world (world-position tr))) (wr (and keep-world (world-rotation tr))))
    (loop for p = pt then (%parent p) while p
          when (eq p tr) do (error "~S cannot be put under its own descendant ~S" x parent))
    (let ((old (%parent tr)) (go (game-object-of tr)))
      (if old
          (setf (%children old) (remove tr (%children old)))
          (when (scene-of go) (setf (scene-roots (scene-of go)) (remove go (scene-roots (scene-of go))))))
      (setf (slot-value tr 'parent) pt)
      (incf *structure-epoch*)
      (if pt
          (setf (%children pt) (append (%children pt) (list tr)))
          (when (scene-of go) (setf (scene-roots (scene-of go)) (append (scene-roots (scene-of go)) (list go)))))
      ;; a parent in another scene (or none): the child goes with it
      (when (and pt (not (eq (scene-of (game-object-of pt)) (scene-of go))))
        (%move-to-scene go (scene-of (game-object-of pt))))
      (%touch tr)
      (when keep-world
        (setf (world-position tr) wp (world-rotation tr) wr))
      ;; turned on or off with the new parent
      (%sync-tree go)
      x)))

(defun children (x) "X's children, as game objects." (mapcar #'game-object-of (%children (%tr x))))
(defun child-count (x) (length (%children (%tr x))))
(defun root-of (x) (loop for tr = (%tr x) then (%parent tr) until (null (%parent tr)) finally (return (game-object-of tr))))

(defun find-child (x path)
  "The descendant of X at PATH, names separated by /, e.g. \"Arm/Hand\"."
  (let ((here (game-object-of x)) (start 0))
    (loop
      (let* ((slash (position #\/ path :start start)) (part (subseq path start slash)))
        (setf here (find part (children here) :key #'name :test #'string=))
        (when (or (null here) (null slash)) (return here))
        (setf start (1+ slash))))))

(defun descendants (x)
  (let ((out '())) (labels ((walk (o) (dolist (c (children o)) (push c out) (walk c)))) (walk (game-object-of x))) (nreverse out)))

(defun walk-objects (fn &optional (scene *scene*))
  "FN on every object in SCENE, each before its children."
  (labels ((walk (o) (funcall fn o) (dolist (c (children o)) (walk c))))
    (dolist (r (copy-list (scene-roots scene))) (walk r))))

;;; ---- making objects and components -------------------------------------------------------------------------------

(defun make-game-object (&optional (name "GameObject") &key (scene *scene*) parent position rotation scale euler tag
                                                           (layer 0) (active t) components)
  "A new game object with a transform, in SCENE (the current one; NIL for none -- a prefab), under PARENT if given.
   COMPONENTS: a list of (class initargs...) added in order."
  (let ((go (make-instance 'game-object :name name :tag tag :layer layer :active active)))
    (let ((tr (make-instance 'transform)))
      (setf (game-object-of tr) go (slot-value go 'transform) tr (components go) (list tr)))
    (when position (setf (local-position go) position))
    (when rotation (setf (local-rotation go) rotation))
    (when euler (setf (local-euler go) euler))
    (when scale (setf (local-scale go) scale))
    (cond (parent (%move-to-scene go nil) (set-parent go parent :keep-world nil))
          (scene (%move-to-scene go scene)))
    (dolist (c components) (apply #'add-component go (if (consp c) c (list c))))
    go))

(defun %move-to-scene (go scene)
  "GO and its descendants into SCENE (or out of every scene)."
  (labels ((walk (o)
             (let ((old (scene-of o)))
               (unless (eq old scene)
                 (when old
                   (remhash o (%scene-objects old))
                   (setf (scene-roots old) (remove o (scene-roots old)))
                   (dolist (c (components o)) (%unregister c old)))
                 (setf (scene-of o) scene)
                 (when scene
                   (setf (gethash o (%scene-objects scene)) t)
                   (dolist (c (components o)) (%register c scene)))))
             (dolist (c (children o)) (walk c))))
    (walk go)
    (incf *structure-epoch*)
    (when (and scene (null (transform-parent go)) (not (member go (scene-roots scene))))
      (setf (scene-roots scene) (append (scene-roots scene) (list go))))
    (%sync-tree go)))

(defun active-p (x)
  "Whether X's object and every parent above it is active (Unity's activeInHierarchy)."
  (loop for tr = (%tr x) then (%parent tr)
        while tr always (active-self (game-object-of tr))))

(defun %live-p (c)
  "Whether C takes part in the frame: enabled, its object active in a scene, not destroyed."
  (let ((go (game-object-of c)))
    (and go (enabled c) (scene-of go) (not (%component-destroyed c)) (not (destroyed-p go)) (active-p go))))

(defun %sync (c)
  "Tell C what has changed about it: AWAKE the first time its object is active in a scene, ON-ENABLE when it comes
   to take part in the frame, ON-DISABLE when it stops."
  (let ((go (game-object-of c)))
    (unless (or (typep c 'transform) (%component-destroyed c) (null go))
      (let ((*scene* (or (scene-of go) *scene*)))
        (when (and (not (%awoken c)) (scene-of go) (active-p go))
          (setf (%awoken c) t)
          (awake c))
        (let ((live (and (%awoken c) (%live-p c))))
          (cond ((and live (not (%seen-live c))) (setf (%seen-live c) t) (on-enable c))
                ((and (not live) (%seen-live c)) (setf (%seen-live c) nil) (on-disable c))))))))

(defun %sync-tree (go)
  (dolist (c (copy-list (components go))) (%sync c))
  (mapc #'%sync-tree (children go)))

(defun %register (c scene)
  (unless (typep c 'transform)
    (push c (%to-start scene))
    (when (%has-method-p #'update c) (vector-push-extend c (%updaters scene)))
    (when (%has-method-p #'fixed-update c) (vector-push-extend c (%fixed-updaters scene)))
    (when (%has-method-p #'late-update c) (vector-push-extend c (%late-updaters scene)))
    (%component-added c scene)))

(defun %unregister (c scene)
  (setf (%to-start scene) (remove c (%to-start scene)))
  (dolist (acc (list #'%updaters #'%fixed-updaters #'%late-updaters))
    (let ((v (funcall acc scene)))
      (let ((i (position c v))) (when i (replace v v :start1 i :start2 (1+ i)) (decf (fill-pointer v))))))
  (%component-removed c scene))

(defgeneric %component-added (component scene)
  (:documentation "Told when COMPONENT joins SCENE: the renderer's and the physics' registries listen.")
  (:method ((c component) scene) (declare (ignore scene)) nil))
(defgeneric %component-removed (component scene)
  (:method ((c component) scene) (declare (ignore scene)) nil))

(defun add-component (x class &rest initargs)
  "A new component of CLASS on X's object, made with INITARGS; its requirements first.  AWAKE and ON-ENABLE run now if
   the object is live, START before its next update."
  (let ((go (game-object-of x)))
    (when (subtypep class 'transform) (error "every game object has its one transform already"))
    (let ((c (apply #'make-instance class initargs)))
      (dolist (r (%component-requires c))
        (unless (get-component go r) (add-component go r)))
      (setf (game-object-of c) go
            (components go) (append (components go) (list c)))
      (when (scene-of go) (%register c (scene-of go)))
      (%sync c)
      c)))

(defun require-component (x class &rest initargs)
  "X's component of CLASS, added if it has none."
  (or (get-component x class) (apply #'add-component x class initargs)))

(defun get-component (x class)
  "X's first component that is a CLASS (or a subclass of it)."
  (find-if (lambda (c) (and (typep c class) (not (%component-destroyed c)))) (components (game-object-of x))))

(defun get-components (x class)
  (remove-if-not (lambda (c) (and (typep c class) (not (%component-destroyed c)))) (components (game-object-of x))))

(defun get-component-in-children (x class &key include-inactive)
  "The first CLASS on X's object or below it, breadth first."
  (let ((queue (list (game-object-of x))))
    (loop while queue
          do (let ((o (pop queue)))
               (when (or include-inactive (active-p o))
                 (let ((c (get-component o class))) (when c (return c)))
                 (setf queue (append queue (children o))))))))

(defun get-components-in-children (x class &key include-inactive)
  (let ((out '()))
    (labels ((walk (o) (when (or include-inactive (active-p o))
                         (setf out (append out (get-components o class)))
                         (mapc #'walk (children o)))))
      (walk (game-object-of x)))
    out))

(defun get-component-in-parent (x class)
  (loop for tr = (%tr x) then (%parent tr) while tr
        do (let ((c (get-component tr class))) (when c (return c)))))

(defun (setf enabled) (on c)
  (setf (slot-value c 'enabled) (and on t))
  (%sync c)
  on)

(defun set-active (x on)
  "Turn X's object on or off, and with it everything under it."
  (let ((go (game-object-of x)))
    (unless (eq (and on t) (active-self go))
      (setf (slot-value go 'active) (and on t))
      (%sync-tree go))
    on))

;;; ---- destroying --------------------------------------------------------------------------------------------------

(defun destroy (x &optional (delay 0))
  "Destroy X -- a game object (with its children) or a component -- at the end of this frame, or DELAY seconds on."
  (if (and delay (plusp delay))
      (start-routine (or (scene-of (game-object-of x)) *scene*)
                     (seq (wait delay) (call (lambda () (destroy x)))))
      (let ((scene (or (scene-of (game-object-of x)) *scene*)))
        (if scene
            (pushnew x (%doomed scene))
            (%destroy-now x))))
  nil)

(defun %destroy-component (c)
  (unless (%component-destroyed c)
    (let ((go (game-object-of c)))
      (when (%seen-live c) (setf (%seen-live c) nil) (on-disable c))
      (when (%awoken c) (on-destroy c))
      (setf (%component-destroyed c) t)
      (when (scene-of go) (%unregister c (scene-of go)))
      (setf (components go) (remove c (components go)))
      (%stop-routines-of c))))

(defun %destroy-now (x)
  (cond ((typep x 'transform) (%destroy-now (game-object-of x)))
        ((typep x 'component) (%destroy-component x))
        ((and (typep x 'game-object) (not (destroyed-p x)))
         (dolist (c (children x)) (%destroy-now c))
         (dolist (c (reverse (components x))) (unless (typep c 'transform) (%destroy-component c)))
         (let ((tr (transform x)) (scene (scene-of x)))
           (when (%parent tr)
             (setf (%children (%parent tr)) (remove tr (%children (%parent tr)))))
           (when scene
             (remhash x (%scene-objects scene))
             (setf (scene-roots scene) (remove x (scene-roots scene)))
             (%unsubscribe-owner scene x)
             (incf *structure-epoch*))
           (%stop-routines-of x)
           (setf (destroyed-p x) t (scene-of x) nil)))))

(defun remove-component (c) (destroy c))

(defun destroy-scene (&optional (scene *scene*))
  "Every object in SCENE destroyed now (ON-DESTROY told), and the scene left empty."
  (let ((*scene* scene))
    (dolist (r (copy-list (scene-roots scene))) (%destroy-now r))
    (setf (%doomed scene) '() (%routines scene) '())))

;;; ---- finding -----------------------------------------------------------------------------------------------------

(defun find-object (name-or-path &optional (scene *scene*))
  "The first active object named NAME, or at a PATH from a root (\"Car/Wheel\")."
  (let ((slash (position #\/ name-or-path)))
    (if slash
        (let ((root (find (subseq name-or-path 0 slash) (scene-roots scene) :key #'name :test #'string=)))
          (and root (find-child root (subseq name-or-path (1+ slash)))))
        (block found
          (walk-objects (lambda (o) (when (and (string= (name o) name-or-path) (active-p o)) (return-from found o)))
                        scene)
          nil))))

(defun find-objects-with-tag (tag &optional (scene *scene*))
  (let ((out '()))
    (walk-objects (lambda (o) (when (and (equal (tag o) tag) (active-p o)) (push o out))) scene)
    (nreverse out)))

(defun find-object-with-tag (tag &optional (scene *scene*)) (first (find-objects-with-tag tag scene)))

(defun find-objects-of-type (class &optional (scene *scene*) &key include-inactive)
  "Every component of CLASS in SCENE (on active objects unless INCLUDE-INACTIVE)."
  (let ((out '()))
    (walk-objects (lambda (o) (when (or include-inactive (active-p o)) (setf out (append out (get-components o class)))))
                  scene)
    out))

(defvar *of-type* (list -1 nil) "(epoch scene . alist of class -> components) for %ALL-OF-TYPE.")

(defun %all-of-type (class scene)
  "Every component of CLASS in SCENE, active or not: looked for again only when a component, parent or scene
   changes (*STRUCTURE-EPOCH*), not each frame.  Callers filter what is live."
  (let ((c *of-type*))
    (unless (and (eql (first c) *structure-epoch*) (eq (second c) scene))
      (setf c (setf *of-type* (list *structure-epoch* scene))))
    (let ((e (assoc class (cddr c) :test #'eq)))
      (unless e
        (setf e (cons class (find-objects-of-type class scene :include-inactive t)))
        (setf (cddr c) (cons e (cddr c))))
      (cdr e))))

(defun find-object-of-type (class &optional (scene *scene*))
  (block found
    (walk-objects (lambda (o) (when (active-p o) (let ((c (get-component o class))) (when c (return-from found c)))))
                  scene)
    nil))

;;; ---- messages and events -----------------------------------------------------------------------------------------

(defun send-message (x message &rest args)
  "Call the generic function MESSAGE (a symbol) on each of X's object's components that has a method for it, with
   ARGS; returns how many answered."
  (let ((gf (and (fboundp message) (fdefinition message))) (n 0))
    (when (typep gf 'generic-function)
      (dolist (c (copy-list (components (game-object-of x))) n)
        (when (and (%live-p c) (compute-applicable-methods gf (cons c args)))
          (apply gf c args) (incf n))))))

(defun broadcast-message (x message &rest args)
  "SEND-MESSAGE to X's object and to everything under it."
  (let ((n (apply #'send-message x message args)))
    (dolist (c (children x) n) (incf n (apply #'broadcast-message c message args)))))

(defun subscribe (event fn &key owner (scene *scene*))
  "Call FN with the ARGS of each (PUBLISH EVENT args...) in SCENE; dropped when OWNER (an object or component) is
   destroyed.  Returns a handle for UNSUBSCRIBE."
  (let ((entry (cons fn owner)))
    (push entry (gethash event (%subscriptions scene)))
    (list event entry)))

(defun unsubscribe (handle &key (scene *scene*))
  (destructuring-bind (event entry) handle
    (setf (gethash event (%subscriptions scene)) (remove entry (gethash event (%subscriptions scene))))))

(defun publish (event &rest args)
  "Tell every subscriber to EVENT in the current scene, oldest first."
  (dolist (e (reverse (gethash event (%subscriptions *scene*))))
    (apply (car e) args)))

(defun %unsubscribe-owner (scene owner)
  (maphash (lambda (k v)
             (setf (gethash k (%subscriptions scene))
                   (remove-if (lambda (e) (or (eq (cdr e) owner)
                                              (and (typep (cdr e) 'component) (eq (game-object-of (cdr e)) owner))))
                              v)))
           (%subscriptions scene)))

;;; ---- the frame ---------------------------------------------------------------------------------------------------

(defvar *fixed-step-hooks* '()
  "Functions of (scene dt) run each fixed step after FIXED-UPDATE: the physics.")
(defvar *frame-hooks* '()
  "Functions of (scene) run each frame before UPDATE: the input's, the audio's.")
(defvar *late-frame-hooks* '()
  "Functions of (scene) run each frame after LATE-UPDATE: animation sampling, particles, the listener.")

(defun %each (vector fn)
  "FN on each live component in VECTOR, which may grow or shrink as FN runs."
  (let ((i 0))
    (loop while (< i (fill-pointer vector))
          do (let ((c (aref vector i)))
               (when (%live-p c) (funcall fn c))
               (when (and (< i (fill-pointer vector)) (eq c (aref vector i))) (incf i))))))

(defun %run-starts (scene)
  (loop while (%to-start scene)
        do (let ((batch (reverse (%to-start scene))) (later '()))
             (setf (%to-start scene) '())
             (dolist (c batch)
               (cond ((%component-destroyed c))
                     ((%live-p c) (unless (%started c) (setf (%started c) t) (start c)))
                     (t (push c later))))               ; not live yet: started when it is
             (setf (%to-start scene) (append (%to-start scene) later))
             (when (equal (%to-start scene) later) (return)))))

(defun %flush-doomed (scene)
  (loop while (%doomed scene)
        do (let ((d (reverse (%doomed scene)))) (setf (%doomed scene) '()) (mapc #'%destroy-now d))))

(defun scene-step (scene dt)
  "One frame of SCENE, DT seconds after the last: starts, fixed steps (and the physics), updates, routines, late
   updates, then what was destroyed is gone."
  (let* ((*scene* scene) (c (scene-clock scene))
         (raw (f (min (max dt 0) *max-delta-time*))) (dt (* raw (clock-scale c))))
    (setf (clock-unscaled-delta c) raw (clock-delta c) dt)
    (incf (clock-unscaled c) raw)
    (incf (clock-time c) dt)
    (incf (clock-frame c))
    (dolist (h *frame-hooks*) (funcall h scene))
    (%run-starts scene)
    ;; FIXED STEPS, as many as the time that passed holds, at most eight (a slow frame does not snowball)
    (incf (clock-accumulator c) dt)
    (let ((fixed (clock-fixed-delta c)) (n 0))
      (loop while (and (>= (clock-accumulator c) fixed) (< n 8))
            do (setf (clock-in-fixed c) t)
               (unwind-protect
                    (progn (%each (%fixed-updaters scene) #'fixed-update)
                           (dolist (h *fixed-step-hooks*) (funcall h scene fixed))
                           (%tick-routines scene fixed :fixed))
                 (setf (clock-in-fixed c) nil))
               (incf (clock-fixed-time c) fixed)
               (decf (clock-accumulator c) fixed)
               (incf n))
      (when (= n 8) (setf (clock-accumulator c) (min (clock-accumulator c) fixed))))
    (%each (%updaters scene) #'update)
    (%tick-routines scene dt :update)
    (%each (%late-updaters scene) #'late-update)
    (dolist (h *late-frame-hooks*) (funcall h scene))
    (%flush-doomed scene)
    scene))
