;;;; gltf.lisp -- glTF 2.0: .gltf (with .bin files or data: URIs) and .glb, read into prefabs.
;;;;
;;;;   (load-gltf "robot.glb")  =>  root, clips, meshes, materials
;;;;
;;;; ROOT is a prefab (in no scene; INSTANTIATE it): an object for the file, the default scene's nodes under it with
;;;; their names and transforms, a MESH-RENDERER on each node with a mesh (a child for each primitive when there are
;;;; several), and an ANIMATION component holding the file's animations as clips (playing the first by itself).
;;;;
;;;; glTF's axes are ours (right-handed, +Y up, -Z forward): nothing is converted.  Read: accessors of every
;;;; component type, normalized, strided and sparse; triangle primitives (POSITION, NORMAL, TEXCOORD_0, indices --
;;;; 32-bit, so meshes past 65535 vertices are fine); materials' base colour factor and texture, emission, BLEND as
;;;; transparent, double-sided as no culling, KHR_materials_unlit; samplers' filter and wrap; animations of
;;;; translation, rotation and scale, LINEAR, STEP or CUBICSPLINE.  Not read (warned of): skins, morph targets, other
;;;; primitive modes, cameras and lights.

(in-package #:stage)

(defexport load-gltf parse-gltf-octets)

;;; ---- bytes -------------------------------------------------------------------------------------------------------

;; A local copy: natrium's BASE64-DECODE (natrium/src/util.lisp) is the org's canonical one; stage keeps no
;; dependency beyond json-simple.  Same results for standard padded/unpadded base64.
(defun %base64-decode (string &key (start 0))
  (let* ((n (- (length string) start))
         (out (make-array (floor (* n 3) 4) :element-type '(unsigned-byte 8)))
         (o 0) (acc 0) (bits 0))
    (loop for i from start below (length string)
          do (let* ((c (char string i))
                    (k (cond ((char<= #\A c #\Z) (- (char-code c) 65))
                             ((char<= #\a c #\z) (+ 26 (- (char-code c) 97)))
                             ((char<= #\0 c #\9) (+ 52 (- (char-code c) 48)))
                             ((char= c #\+) 62) ((char= c #\/) 63)
                             ((char= c #\-) 62) ((char= c #\_) 63)
                             (t nil))))
               (when k
                 (setf acc (logior (ash (logand acc #xFFFF) 6) k)) (incf bits 6)
                 (when (>= bits 8)
                   (decf bits 8)
                   (setf (aref out o) (ldb (byte 8 bits) acc)) (incf o)))))
    (subseq out 0 o)))

(declaim (inline %u8 %u16 %u32le))
(defun %u8 (b i) (aref b i))
(defun %u16 (b i) (logior (aref b i) (ash (aref b (1+ i)) 8)))
(defun %u32le (b i) (logior (aref b i) (ash (aref b (+ i 1)) 8) (ash (aref b (+ i 2)) 16) (ash (aref b (+ i 3)) 24)))

(defun %bits-single (bits)
  "The IEEE 754 single whose bits are BITS (infinities and NaNs as the largest finite value, or 0)."
  (let* ((sign (ldb (byte 1 31) bits)) (e (ldb (byte 8 23) bits)) (m (ldb (byte 23 0) bits))
         (v (cond ((= e 0) (scale-float (float m 1.0) -149))
                  ((= e 255) (if (zerop m) most-positive-single-float 0.0))
                  (t (scale-float (float (logior m #x800000) 1.0) (- e 150))))))
    (if (= sign 1) (- v) v)))

(defun %component (b at type normalized)
  "One component of TYPE (a glTF componentType) at AT in B, as a number (normalized integers to -1..1 or 0..1)."
  (ecase type
    (5126 (%bits-single (%u32le b at)))
    (5120 (let ((x (%u8 b at))) (setf x (if (>= x 128) (- x 256) x)) (if normalized (max -1.0 (/ x 127.0)) x)))
    (5121 (let ((x (%u8 b at))) (if normalized (/ x 255.0) x)))
    (5122 (let ((x (%u16 b at))) (setf x (if (>= x 32768) (- x 65536) x)) (if normalized (max -1.0 (/ x 32767.0)) x)))
    (5123 (let ((x (%u16 b at))) (if normalized (/ x 65535.0) x)))
    (5125 (%u32le b at))))

(defun %component-size (type) (ecase type ((5120 5121) 1) ((5122 5123) 2) ((5125 5126) 4)))

(defun %type-count (type)
  (cond ((string= type "SCALAR") 1) ((string= type "VEC2") 2) ((string= type "VEC3") 3) ((string= type "VEC4") 4)
        ((string= type "MAT2") 4) ((string= type "MAT3") 9) ((string= type "MAT4") 16)
        (t (error "glTF: unknown accessor type ~S" type))))

;;; ---- the document ------------------------------------------------------------------------------------------------

(defstruct (gltf (:constructor %make-gltf)) json buffers directory (textures (make-hash-table)) (materials nil))

(defun %get (obj key &optional default)
  (if (hash-table-p obj)
      (multiple-value-bind (v found) (gethash key obj) (if (and found (not (eq v 'null))) v default))
      default))

(defun %arr (obj key) (let ((v (%get obj key))) (if (vectorp v) v #())))
(defun %nth (obj key i) (let ((a (%arr obj key))) (and i (< -1 i (length a)) (aref a i))))

(defun %buffer-octets (uri directory)
  (cond ((and (> (length uri) 5) (string= "data:" uri :end2 5))
         (let ((comma (position #\, uri)))
           (if (search ";base64" uri :end2 comma)
               (%base64-decode uri :start (1+ comma))
               (error "glTF: only base64 data URIs are read"))))
        (t (%read-octets (merge-pathnames (%uri-unescape uri) directory)))))

(defun %uri-unescape (s)
  "%20 and the like in a relative URI."
  (with-output-to-string (out)
    (let ((i 0))
      (loop while (< i (length s))
            do (let ((c (char s i)))
                 (if (and (char= c #\%) (< (+ i 2) (length s)))
                     (progn (write-char (code-char (parse-integer s :start (1+ i) :end (+ i 3) :radix 16)) out) (incf i 3))
                     (progn (write-char c out) (incf i))))))))

(defun %buffer-view (g index)
  "(values octets offset length stride) of the bufferView INDEX."
  (let* ((bv (%nth (gltf-json g) "bufferViews" index))
         (buf (aref (gltf-buffers g) (%get bv "buffer" 0))))
    (values buf (%get bv "byteOffset" 0) (%get bv "byteLength" 0) (%get bv "byteStride" nil))))

(defun %accessor (g index)
  "The accessor INDEX as (values flat-vector count components): numbers, normalized where it says."
  (let* ((acc (%nth (gltf-json g) "accessors" index))
         (count (%get acc "count" 0)) (type (%get acc "componentType")) (nc (%type-count (%get acc "type")))
         (normalized (%get acc "normalized" nil))
         (out (make-array (* count nc) :element-type 'single-float :initial-element 0.0)))
    (when (%get acc "bufferView")
      (multiple-value-bind (buf off len stride) (%buffer-view g (%get acc "bufferView"))
        (declare (ignore len))
        (let* ((csize (%component-size type)) (stride (or stride (* csize nc)))
               (base (+ off (%get acc "byteOffset" 0))))
          (dotimes (i count)
            (dotimes (k nc)
              (setf (aref out (+ (* i nc) k)) (f (%component buf (+ base (* i stride) (* k csize)) type normalized))))))))
    ;; SPARSE: some elements replaced
    (let ((sp (%get acc "sparse")))
      (when sp
        (let* ((n (%get sp "count")) (ix (%get sp "indices")) (vals (%get sp "values")))
          (multiple-value-bind (ib ioff) (%buffer-view g (%get ix "bufferView"))
            (multiple-value-bind (vb voff) (%buffer-view g (%get vals "bufferView"))
              (let* ((itype (%get ix "componentType")) (isize (%component-size itype))
                     (ibase (+ ioff (%get ix "byteOffset" 0))) (vbase (+ voff (%get vals "byteOffset" 0)))
                     (csize (%component-size type)))
                (dotimes (j n)
                  (let ((at (%component ib (+ ibase (* j isize)) itype nil)))
                    (dotimes (k nc)
                      (setf (aref out (+ (* at nc) k))
                            (f (%component vb (+ vbase (* (+ (* j nc) k) csize)) type normalized))))))))))))
    (values out count nc)))

(defun %accessor-indices (g index)
  (multiple-value-bind (v count) (%accessor g index)
    (let ((out (make-array count :element-type '(unsigned-byte 32))))
      (dotimes (i count out) (setf (aref out i) (round (aref v i)))))))

;;; ---- textures and materials --------------------------------------------------------------------------------------

(defun %gltf-texture (g index)
  (or (gethash index (gltf-textures g))
      (setf (gethash index (gltf-textures g))
            (let* ((tex (%nth (gltf-json g) "textures" index))
                   (img (%nth (gltf-json g) "images" (%get tex "source")))
                   (sampler (%nth (gltf-json g) "samplers" (%get tex "sampler")))
                   (texture
                     (cond ((null img) nil)
                           ((%get img "bufferView")
                            (multiple-value-bind (buf off len) (%buffer-view g (%get img "bufferView"))
                              (decode-texture (subseq buf off (+ off len)) :name (%get img "name"))))
                           ((%get img "uri")
                            (let ((uri (%get img "uri")))
                              (if (and (> (length uri) 5) (string= "data:" uri :end2 5))
                                  (decode-texture (%buffer-octets uri nil) :name (%get img "name"))
                                  (load-texture (merge-pathnames (%uri-unescape uri) (gltf-directory g)))))))))
              (when (and texture sampler)
                (when (eql (%get sampler "magFilter") 9728) (setf (texture-filter texture) :nearest))
                (when (member (%get sampler "wrapS" 10497) '(33071)) (setf (texture-wrap texture) :clamp)))
              texture))))

(defun %gltf-material (g index)
  (let* ((m (%nth (gltf-json g) "materials" index))
         (pbr (%get m "pbrMetallicRoughness"))
         (factor (%get pbr "baseColorFactor" #(1 1 1 1)))
         (tex (%get pbr "baseColorTexture"))
         (emissive (%get m "emissiveFactor" #(0 0 0)))
         (mat (make-material :name (%get m "name")
                             :color (coerce factor 'list)
                             :emission (coerce emissive 'list)
                             :shader (if (%get (%get m "extensions") "KHR_materials_unlit") :unlit :lit)
                             :transparent (equal (%get m "alphaMode") "BLEND")
                             :cull (if (%get m "doubleSided" nil) :none :back))))
    (when tex (setf (material-texture mat) (%gltf-texture g (%get tex "index"))))
    ;; roughness: a smooth surface shines more (a rough guess at Blinn-Phong)
    (let ((rough (%get pbr "roughnessFactor" 1.0)))
      (setf (material-shininess mat) (f (+ 4 (* 124 (- 1 rough) (- 1 rough))))
            (material-specular mat) (f (* 0.5 (- 1 rough)))))
    mat))

(defun %material-at (g index)
  (if index (aref (gltf-materials g) index) (default-material)))

;;; ---- meshes ------------------------------------------------------------------------------------------------------

(defun %primitive-mesh (g prim name)
  "A MESH from the primitive PRIM, or NIL if it is not triangles."
  (let ((mode (%get prim "mode" 4)) (attrs (%get prim "attributes")))
    (cond ((/= mode 4) (warn "stage: glTF primitive mode ~D is not read (triangles only)" mode) nil)
          ((null (%get attrs "POSITION")) nil)
          (t
           (when (%get prim "targets") (warn "stage: glTF morph targets are not read"))
           (let ((positions (%accessor g (%get attrs "POSITION")))
                 (normals (and (%get attrs "NORMAL") (%accessor g (%get attrs "NORMAL"))))
                 (uvs (and (%get attrs "TEXCOORD_0") (%accessor g (%get attrs "TEXCOORD_0"))))
                 (indices (and (%get prim "indices") (%accessor-indices g (%get prim "indices")))))
             (make-mesh :positions positions :normals normals :uvs uvs :indices indices :name name))))))

;;; ---- loading -----------------------------------------------------------------------------------------------------

(defun %glb-chunks (octets)
  "(values json-start json-end bin) of a .glb's octets."
  (unless (and (> (length octets) 20) (= (%u32le octets 0) #x46546C67)) (error "glTF: not a .glb file"))
  (let ((pos 12) (json nil) (bin nil) (total (min (length octets) (%u32le octets 8))))
    (loop while (<= (+ pos 8) total)
          do (let ((len (%u32le octets pos)) (type (%u32le octets (+ pos 4))))
               (case type
                 (#x4E4F534A (setf json (cons (+ pos 8) (+ pos 8 len))))
                 (#x004E4942 (setf bin (subseq octets (+ pos 8) (+ pos 8 len)))))
               (incf pos (+ 8 len))))
    (values (car json) (cdr json) bin)))

(defun parse-gltf-octets (octets &key directory (name "gltf"))
  "A glTF document (.gltf text or .glb, as octets) read into a prefab: (values root clips meshes materials).
   DIRECTORY is where its relative URIs point."
  (multiple-value-bind (json bin)
      (if (and (> (length octets) 4) (= (%u32le octets 0) #x46546C67))
          (multiple-value-bind (s e bin) (%glb-chunks octets)
            (values (json-simple:parse octets :start s :end e) bin))
          (values (json-simple:parse octets) nil))
    (let* ((g (%make-gltf :json json :directory directory))
           (meshes '()))
      ;; the buffers: a .glb's first may have no URI, its BIN chunk
      (setf (gltf-buffers g)
            (map 'vector (lambda (b) (let ((uri (%get b "uri"))) (if uri (%buffer-octets uri directory) bin)))
                 (%arr json "buffers")))
      (setf (gltf-materials g) (let ((v (%arr json "materials")))
                                 (coerce (loop for i below (length v) collect (%gltf-material g i)) 'vector)))
      (when (plusp (length (%arr json "skins"))) (warn "stage: glTF skins are not read; the meshes stay in bind pose"))
      ;; each glTF mesh: a list of (mesh material) for its primitives
      (let* ((gmeshes (%arr json "meshes"))
             (made (coerce (loop for i below (length gmeshes)
                                 collect (let* ((gm (aref gmeshes i))
                                                (prims (%arr gm "primitives")))
                                           (loop for p across prims for k from 0
                                                 for m = (%primitive-mesh g p (format nil "~A~@[.~D~]"
                                                                                       (%get gm "name" (format nil "mesh~D" i))
                                                                                       (and (> (length prims) 1) k)))
                                                 when m do (push m meshes)
                                                 when m collect (list m (%material-at g (%get p "material"))))))
                           'vector))
             (nodes (%arr json "nodes"))
             (node-objects (make-array (length nodes) :initial-element nil))
             (root (make-game-object name :scene nil)))
        (labels ((build (i parent)
                   (let* ((nd (aref nodes i))
                          (o (make-game-object (%get nd "name" (format nil "node~D" i)) :scene nil :parent parent)))
                     (setf (aref node-objects i) o)
                     (let ((m (%get nd "matrix")))
                       (if m
                           (multiple-value-bind (p r s) (mat4-decompose (mat4-from-list m))
                             (setf (local-position o) p (local-rotation o) r (local-scale o) s))
                           (progn
                             (let ((tr (%get nd "translation"))) (when tr (setf (local-position o) (%floats tr))))
                             (let ((r (%get nd "rotation"))) (when r (setf (local-rotation o) (%floats r))))
                             (let ((s (%get nd "scale"))) (when s (setf (local-scale o) (%floats s))))))))
                   (let ((mi (%get (aref nodes i) "mesh")))
                     (when mi
                       (let ((prims (aref made mi)) (o (aref node-objects i)))
                         (if (= (length prims) 1)
                             (add-component o 'mesh-renderer :mesh (first (first prims)) :material (second (first prims)))
                             (loop for (m mat) in prims
                                   do (add-component (make-game-object (mesh-name m) :scene nil :parent o)
                                                     'mesh-renderer :mesh m :material mat))))))
                   (loop for c across (%arr (aref nodes i) "children") do (build c (aref node-objects i)))))
          (let* ((scenes (%arr json "scenes"))
                 (scene (%nth json "scenes" (%get json "scene" 0)))
                 (tops (if (plusp (length scenes))
                           (coerce (%arr scene "nodes") 'list)
                           (let ((children (loop for nd across nodes append (coerce (%arr nd "children") 'list))))
                             (loop for i below (length nodes) unless (member i children) collect i)))))
            (dolist (i tops) (build i root))))
        ;; ANIMATIONS: clips whose tracks name nodes by their path below the root
        (flet ((path-of (o)
                 (let ((names '()))
                   (loop for tr = (transform o) then (transform-parent tr)
                         while (and tr (not (eq (game-object-of tr) root)))
                         do (push (name (game-object-of tr)) names))
                   (format nil "~{~A~^/~}" names))))
          (let ((clips
                  (loop for anim across (%arr json "animations") for ai from 0
                        collect
                        (let ((samplers (%arr anim "samplers")) (tracks '()))
                          (loop for ch across (%arr anim "channels")
                                do (let* ((target (%get ch "target")) (node (%get target "node"))
                                          (path (%get target "path"))
                                          (sm (aref samplers (%get ch "sampler")))
                                          (interp (%get sm "interpolation" "LINEAR"))
                                          (o (and node (aref node-objects node)))
                                          (prop (cond ((equal path "translation") :position)
                                                      ((equal path "rotation") :rotation)
                                                      ((equal path "scale") :scale))))
                                     (cond ((null o))
                                           ((null prop) (warn "stage: glTF animation of ~A is not read" path))
                                           (t
                                            (let* ((times (%accessor g (%get sm "input")))
                                                   (n (length times)))
                                              (multiple-value-bind (out count nc) (%accessor g (%get sm "output"))
                                                (declare (ignore count))
                                                (flet ((elt-at (i) (subseq out (* i nc) (* (1+ i) nc))))
                                                  (let* ((cubic (equal interp "CUBICSPLINE"))
                                                         (keys (loop for i below n
                                                                     collect (if cubic
                                                                                 (make-keyframe (aref times i) (elt-at (1+ (* 3 i)))
                                                                                                (elt-at (* 3 i)) (elt-at (+ 2 (* 3 i))))
                                                                                 (make-keyframe (aref times i) (elt-at i))))))
                                                    (push (make-track (path-of o) prop
                                                                      (make-curve keys :interpolation (cond (cubic :hermite)
                                                                                                            ((equal interp "STEP") :step)
                                                                                                            (t :linear))
                                                                                       :kind (if (eq prop :rotation) :quaternion :vector)))
                                                          tracks)))))))))
                          (make-clip (%get anim "name" (format nil "animation~D" ai)) (nreverse tracks) :wrap :loop)))))
            (when clips (add-component root 'animation :clips clips))
            (values root clips (nreverse meshes) (coerce (gltf-materials g) 'list))))))))

(defun load-gltf (path)
  "The glTF (.gltf or .glb) at PATH as a prefab: (values root clips meshes materials).  INSTANTIATE the root."
  (parse-gltf-octets (%read-octets path) :directory (uiop:pathname-directory-pathname path)
                                         :name (or (pathname-name path) "gltf")))
