;;;; prefab.lisp -- copies and saved forms: INSTANTIATE, prefabs written as data, scenes saved and loaded.
;;;;
;;;; INSTANTIATE copies a game object and everything under it -- its components' fields copied, and a field that
;;;; pointed into the original pointing at the same place in the copy, as Unity's does.  A PREFAB is any game object
;;;; outside a scene (MAKE-GAME-OBJECT ... :SCENE NIL), or a SPEC: the same thing as a plain list,
;;;;
;;;;   (:object :name "Crate" :position (0 1 0) :scale (2 2 2)
;;;;    :components ((mesh-renderer :mesh (:asset "cube") :material (:asset "crate"))
;;;;                 (box-collider) (rigidbody :mass 2.0))
;;;;    :children ((:object :name "Lid" :position (0 0.5 0))))
;;;;
;;;; which SPAWN makes live and OBJECT-SPEC writes.  SAVE-SCENE writes a whole scene as one such form (or to a file),
;;;; LOAD-SCENE reads it back.  Field values are numbers, strings, symbols, lists and vectors as they are; objects and
;;;; components in the same scene as (:object id) / (:component id index); meshes, materials, textures and clips by
;;;; name, (:asset "name"), from the asset registry (REGISTER-ASSET).

(in-package #:stage)

(defexport instantiate spawn object-spec save-scene load-scene register-asset find-asset asset-name *assets*)

;;; ---- the asset registry ------------------------------------------------------------------------------------------

(defvar *assets* (make-hash-table :test 'equal) "Named assets, so saved scenes can point at them.")
(defvar *asset-names* (make-hash-table :test 'eq))

(defun register-asset (name asset)
  "Give ASSET (a mesh, a material, a texture, a clip ...) the NAME saved scenes know it by; returns ASSET."
  (setf (gethash name *assets*) asset (gethash asset *asset-names*) name)
  asset)

(defun find-asset (name &optional (errorp t))
  (or (gethash name *assets*) (and errorp (error "no asset named ~S" name))))

(defun asset-name (asset) (gethash asset *asset-names*))

;;; ---- copying -----------------------------------------------------------------------------------------------------

(defgeneric copy-field (value)
  (:documentation "A field's value as a copy gets it: vectors copied (so the two do not share a position), the rest
   shared.")
  (:method ((v t)) v)
  (:method ((v vector)) (if (stringp v) v (copy-seq v)))
  (:method ((v cons)) (copy-tree v)))

(defun %remap (value map)
  "VALUE, with objects and components of the original replaced by their copies."
  (cond ((or (typep value 'game-object) (typep value 'component)) (gethash value map value))
        ((consp value) (let ((a (%remap (car value) map)) (d (%remap (cdr value) map)))
                         (if (and (eq a (car value)) (eq d (cdr value))) value (cons a d))))
        ((and (simple-vector-p value) (some (lambda (x) (or (typep x 'game-object) (typep x 'component))) value))
         (map 'vector (lambda (x) (%remap x map)) value))
        (t value)))

(defgeneric after-copy (component original)
  (:documentation "Told after INSTANTIATE has filled COMPONENT's fields from ORIGINAL's: copy what the fields do not
   say (a mesh renderer's own material, say).")
  (:method ((c component) original) (declare (ignore original)) nil))

(defun instantiate (original &key (scene *scene*) parent position rotation name)
  "A copy of ORIGINAL (a game object, or a component's object) and everything under it, in SCENE (under PARENT if
   given), at POSITION and ROTATION in the world if given.  Its components are awoken as a new object's are."
  (let* ((src (game-object-of original)) (map (make-hash-table :test 'eq)) (made '()))
    (labels ((shell (o parent-tr)
               ;; the objects and their components, fields not yet filled, out of any scene
               (let ((c (make-instance 'game-object :name (name o) :tag (tag o) :layer (layer o) :active (active-self o))))
                 (let ((tr (make-instance 'transform)))
                   (setf (game-object-of tr) c (slot-value c 'transform) tr (components c) (list tr))
                   (setf (gethash (transform o) map) tr)
                   (setf (slot-value tr 'local-position) (vcopy (local-position o))
                         (slot-value tr 'local-rotation) (vcopy (local-rotation o))
                         (slot-value tr 'local-scale) (vcopy (local-scale o)))
                   (when parent-tr
                     (setf (slot-value tr 'parent) parent-tr)
                     (incf *structure-epoch*)
                     (setf (%children parent-tr) (append (%children parent-tr) (list tr)))))
                 (setf (gethash o map) c)
                 (dolist (comp (rest (components o)))
                   (unless (%component-destroyed comp)
                     (let ((k (make-instance (class-of comp))))
                       (setf (slot-value k 'enabled) (enabled comp) (game-object-of k) c)
                       (setf (components c) (append (components c) (list k)))
                       (setf (gethash comp map) k)
                       (push (cons k comp) made))))
                 (dolist (child (children o)) (shell child (transform c)))
                 c)))
      (let ((copy (shell src nil)))
        (setf (name copy) (or name (name src)))
        ;; the fields, pointing into the copy where they pointed into the original
        (dolist (pair made)
          (destructuring-bind (k . comp) pair
            (dolist (fld (component-fields comp))
              (setf (slot-value k fld) (%remap (copy-field (slot-value comp fld)) map)))
            (after-copy k comp)))
        (when position (setf (local-position copy) position))
        (when rotation (setf (local-rotation copy) rotation))
        (cond (parent (set-parent copy parent :keep-world (or position rotation)))
              (scene (%move-to-scene copy scene)))
        (when (and parent position) (setf (world-position copy) position))
        (when (and parent rotation) (setf (world-rotation copy) rotation))
        copy))))

;;; ---- specs: objects as plain data --------------------------------------------------------------------------------

(defun %floats-list (v) (map 'list (lambda (x) (if (= x (fround x)) (if (zerop x) 0 (round x)) x)) v))

(defun %encode (value ids)
  "VALUE as plain data."
  (cond ((or (null value) (eq value t) (numberp value) (stringp value) (symbolp value) (characterp value)) value)
        ((typep value 'game-object) (let ((id (gethash value ids))) (and id (list :object id))))
        ((typep value 'component)
         (let ((id (gethash (game-object-of value) ids)))
           (and id (list :component id (position value (components (game-object-of value)))))))
        ((asset-name value) (list :asset (asset-name value)))
        ((typep value '(simple-array single-float (*))) (cons :vec (%floats-list value)))
        ((consp value) (cons :list (mapcar (lambda (x) (%encode x ids)) value)))
        ((and (vectorp value) (not (stringp value))) (cons :vector (map 'list (lambda (x) (%encode x ids)) value)))
        (t (warn "stage: ~S is not saved (no asset name, not plain data)" value) nil)))

(defun %decode (form ids fixups target)
  "FORM back to a value; references to objects not made yet are left to FIXUPS, a list of (setter . form)."
  (cond ((and (consp form) (keywordp (car form)))
         (case (car form)
           (:vec (let ((v (make-array (length (cdr form)) :element-type 'single-float)))
                   (loop for x in (cdr form) for i from 0 do (setf (aref v i) (f x))) v))
           (:list (mapcar (lambda (x) (%decode x ids fixups target)) (cdr form)))
           (:vector (map 'vector (lambda (x) (%decode x ids fixups target)) (cdr form)))
           (:asset (find-asset (second form)))
           ((:object :component)
            (if (and (eq (car form) :object) (keywordp (second form)))
                (spawn form :scene nil)        ; a whole object spec as a value: a prefab
                (progn (push (cons target form) (car fixups)) nil)))
           (t form)))
        ((consp form) (mapcar (lambda (x) (%decode x ids fixups target)) form))
        (t form)))

(defun %resolve (form ids)
  (destructuring-bind (kind id &optional index) form
    (let ((o (gethash id ids)))
      (if (eq kind :object) o (and o index (nth index (components o)))))))

(defun %vec-of (x)
  (and x (if (vectorp x)
             (vcopy x)
             (let ((v (make-array (length x) :element-type 'single-float)))
               (loop for e in x for i from 0 do (setf (aref v i) (f e)))
               v))))

(defun spawn (spec &key (scene *scene*) parent position rotation)
  "Make SPEC (an :OBJECT form) live in SCENE, under PARENT if given; returns the root object."
  (let ((ids (make-hash-table)) (fixups (list '())) (made '()))
    (labels ((build (spec parent-go)
               (destructuring-bind (&key (name "GameObject") tag (layer 0) (active t) id position rotation euler
                                      scale components children &allow-other-keys)
                   (cdr spec)
                 (let ((o (make-game-object name :scene nil :tag tag :layer layer :active active)))
                   (when id (setf (gethash id ids) o))
                   (when position (setf (local-position o) (%vec-of position)))
                   (when rotation (setf (local-rotation o) (let ((q (%vec-of rotation))) (if (= (length q) 4) q (quat-identity)))))
                   (when euler (setf (local-euler o) euler))
                   (when scale (setf (local-scale o) (if (numberp scale) scale (%vec-of scale))))
                   (when parent-go (set-parent o parent-go :keep-world nil))
                   (dolist (cs components)
                     (destructuring-bind (class &rest args) (if (consp cs) cs (list cs))
                       ;; made with no fields, so AWAKE (later, in the scene) sees them all filled
                       (let ((c (make-instance class)))
                         (setf (game-object-of c) o (components o) (append (components o) (list c)))
                         (loop for (key val) on args by #'cddr
                               do (if (eq key :enabled)
                                      (setf (slot-value c 'enabled) val)
                                      (let ((slot (intern (symbol-name key) (symbol-package class))))
                                        (unless (slot-exists-p c slot)
                                          (setf slot (find (symbol-name key) (component-fields c) :key #'symbol-name
                                                                                                   :test #'string=)))
                                        (if slot
                                            (setf (slot-value c slot)
                                                  (%decode val ids fixups (cons c slot)))
                                            (warn "stage: ~S has no field ~S" class key)))))
                         (push c made))))
                   ;; requirements met, as ADD-COMPONENT meets them
                   (dolist (c (rest (components o)))
                     (dolist (r (%component-requires c))
                       (unless (get-component o r)
                         (let ((k (make-instance r)))
                           (setf (game-object-of k) o (components o) (append (components o) (list k)))))))
                   (dolist (cs children) (build cs o))
                   o))))
      (let ((root (build spec nil)))
        (dolist (fx (car fixups))
          (destructuring-bind ((c . slot) . form) fx
            (setf (slot-value c slot) (%resolve form ids))))
        (when position (setf (local-position root) position))
        (when rotation (setf (local-rotation root) rotation))
        (cond (parent (%move-to-scene root nil) (set-parent root parent :keep-world nil))
              (scene (%move-to-scene root scene)))
        root))))

(defun object-spec (x &optional (ids (let ((h (make-hash-table :test 'eq)) (n 0))
                                       (labels ((number-all (o) (setf (gethash o h) (incf n)) (mapc #'number-all (children o))))
                                         (number-all (game-object-of x)))
                                       h)))
  "X's object and everything under it as an :OBJECT spec, which SPAWN makes again."
  (let ((o (game-object-of x)))
    (list* :object :name (name o) :id (gethash o ids)
           (append (when (tag o) (list :tag (tag o)))
                   (unless (zerop (layer o)) (list :layer (layer o)))
                   (unless (active-self o) (list :active nil))
                   (list :position (%floats-list (local-position o))
                         :rotation (%floats-list (local-rotation o))
                         :scale (%floats-list (local-scale o)))
                   (let ((cs (loop for c in (rest (components o))
                                   collect (cons (class-name (class-of c))
                                                 (append (unless (enabled c) (list :enabled nil))
                                                         (loop for fld in (component-fields c)
                                                               append (list (intern (symbol-name fld) :keyword)
                                                                            (%encode (slot-value c fld) ids))))))))
                     (when cs (list :components cs)))
                   (let ((kids (mapcar (lambda (k) (object-spec k ids)) (children o))))
                     (when kids (list :children kids)))))))

(defun save-scene (&optional (scene *scene*) file)
  "SCENE as one form; written to FILE (readably) if given."
  (let* ((ids (make-hash-table :test 'eq)) (n 0))
    (walk-objects (lambda (o) (setf (gethash o ids) (incf n))) scene)
    (let ((form (list :scene :name (scene-name scene)
                      :ambient (%floats-list (scene-ambient scene))
                      :clear-color (%floats-list (scene-clear-color scene))
                      :fog (let ((fg (scene-fog scene)))
                             (and fg (list (first fg) (second fg) (%floats-list (third fg)))))
                      :objects (mapcar (lambda (r) (object-spec r ids)) (scene-roots scene)))))
      (when file
        (with-open-file (out file :direction :output :if-exists :supersede)
          (with-standard-io-syntax
            (let ((*package* (find-package '#:stage)) (*print-readably* nil))
              (prin1 form out) (terpri out)))))
      form)))

(defun load-scene (form-or-file)
  "A new scene (made current) from SAVE-SCENE's form, or from the file it wrote -- read with *READ-EVAL* off."
  (let ((form (if (consp form-or-file)
                  form-or-file
                  (with-open-file (in form-or-file)
                    (with-standard-io-syntax
                      (let ((*package* (find-package '#:stage)) (*read-eval* nil)) (read in)))))))
    (destructuring-bind (&key (name "Scene") ambient clear-color fog objects) (cdr form)
      (let ((scene (make-scene name)))
        (when ambient (setf (scene-ambient scene) (%vec-of ambient)))
        (when clear-color (setf (scene-clear-color scene) (%vec-of clear-color)))
        (when fog (setf (scene-fog scene) (list (first fog) (second fog) (%vec-of (third fog)))))
        ;; one id space across the roots, so references between them hold: spawn them under a holder, then lift
        (let* ((holder (spawn (list :object :name "holder" :children objects) :scene nil)))
          (dolist (c (children holder))
            (set-parent c nil :keep-world nil)
            (%move-to-scene c scene))
          (%destroy-now holder))
        scene))))
