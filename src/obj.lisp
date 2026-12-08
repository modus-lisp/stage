;;;; obj.lisp -- Wavefront OBJ meshes with their MTL materials, and loading pictures as textures.
;;;;
;;;;   (load-obj "ship.obj")                    a prefab (in no scene): a child a group / material, each with a
;;;;                                            MESH-RENDERER; INSTANTIATE it into a scene
;;;;   (parse-obj-string text)                  the meshes alone: a list of (name material-name mesh)
;;;;   (load-texture "wood.png")                a TEXTURE, through *IMAGE-LOADER*
;;;;
;;;; Faces of any size are fanned into triangles; negative indices count back from the last vertex; V is flipped
;;;; (OBJ's run bottom-up, a texture's rows top first).  Pictures decode through *IMAGE-DECODER*, which uses pigment
;;;; when it is loaded (it is not a dependency: the engine runs where pigment does not).

(in-package #:stage)

(defexport load-obj parse-obj-string parse-mtl-string load-texture decode-texture *image-loader* *image-decoder*)

;;; ---- pictures ----------------------------------------------------------------------------------------------------

(defun %read-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b)))

(defun %pigment-decode (octets)
  "OCTETS (PNG, JPEG, WebP ...) as a texture through pigment, if it is loaded; else NIL."
  (let* ((pkg (find-package "PIGMENT"))
         (decode (and pkg (find-symbol "DECODE-IMAGE-BYTES" pkg)))
         (w (and pkg (find-symbol "IMG-W" pkg))) (h (and pkg (find-symbol "IMG-H" pkg)))
         (rgba (and pkg (find-symbol "IMG-RGBA" pkg))))
    (when (and decode w h rgba (fboundp decode))
      (let ((img (ignore-errors (funcall decode octets))))
        (when (and img (plusp (funcall w img)) (plusp (funcall h img)))
          (make-texture (funcall w img) (funcall h img) :rgba (funcall rgba img)))))))

(defvar *image-decoder* #'%pigment-decode
  "A function of an octet vector (an encoded picture) returning a TEXTURE, or NIL if it cannot.")

(defun decode-texture (octets &key name)
  (let ((tx (and *image-decoder* (funcall *image-decoder* octets))))
    (when (and tx name) (setf (texture-name tx) name))
    tx))

(defun %default-image-loader (path)
  (let ((octets (ignore-errors (%read-octets path))))
    (and octets (decode-texture octets :name (file-namestring path)))))

(defvar *image-loader* #'%default-image-loader
  "A function of a pathname returning a TEXTURE, or NIL if it cannot.")

(defun load-texture (path)
  "The picture at PATH as a texture, or NIL (with a warning) if it cannot be read."
  (or (funcall *image-loader* path)
      (progn (warn "stage: cannot load the picture ~A" path) nil)))

;;; ---- text --------------------------------------------------------------------------------------------------------

(defun %words (line)
  "LINE split at spaces and tabs."
  (let ((out '()) (start nil))
    (dotimes (i (length line))
      (let ((c (char line i)))
        (if (member c '(#\Space #\Tab #\Return))
            (when start (push (subseq line start i) out) (setf start nil))
            (unless start (setf start i)))))
    (when start (push (subseq line start) out))
    (nreverse out)))

(defun %parse-number (s &optional (default 0.0))
  "S (as \"-1.5e3\") as a single-float, without the reader."
  (let ((i 0) (n (length s)) (sign 1) (mant 0) (scale 0) (exp 0) (esign 1) (digits nil))
    (when (and (< i n) (member (char s i) '(#\+ #\-))) (when (char= (char s i) #\-) (setf sign -1)) (incf i))
    (loop while (and (< i n) (digit-char-p (char s i)))
          do (setf mant (+ (* mant 10) (digit-char-p (char s i))) digits t) (incf i))
    (when (and (< i n) (char= (char s i) #\.))
      (incf i)
      (loop while (and (< i n) (digit-char-p (char s i)))
            do (setf mant (+ (* mant 10) (digit-char-p (char s i))) digits t) (decf scale) (incf i)))
    (when (and (< i n) (char-equal (char s i) #\e))
      (incf i)
      (when (and (< i n) (member (char s i) '(#\+ #\-))) (when (char= (char s i) #\-) (setf esign -1)) (incf i))
      (loop while (and (< i n) (digit-char-p (char s i)))
            do (setf exp (+ (* exp 10) (digit-char-p (char s i)))) (incf i)))
    (if digits
        (f (* sign mant (expt 10 (+ scale (* esign exp)))))
        default)))

(defun %parse-int (s) (if (or (null s) (string= s "")) nil (parse-integer s :junk-allowed t)))

(defun %lines (string)
  (let ((out '()) (start 0))
    (loop for nl = (position #\Newline string :start start)
          do (push (subseq string start (or nl (length string))) out)
             (if nl (setf start (1+ nl)) (return)))
    (nreverse out)))

;;; ---- MTL ---------------------------------------------------------------------------------------------------------

(defun parse-mtl-string (string &key directory)
  "An MTL file's materials: a hash table of name -> MATERIAL (Kd colour, d / Tr opacity, Ke emission, Ns shininess,
   map_Kd texture loaded from DIRECTORY)."
  (let ((out (make-hash-table :test 'equal)) (m nil))
    (dolist (line (%lines string) out)
      (let ((w (%words line)))
        (when w
          (let ((key (first w)) (args (rest w)))
            (cond ((string= key "newmtl")
                   (setf m (make-material :name (format nil "~{~A~^ ~}" args)))
                   (setf (gethash (material-name m) out) m))
                  ((null m))
                  ((string= key "Kd")
                   (let ((c (material-color m)))
                     (setf (material-color m) (vec4 (%parse-number (first args)) (%parse-number (second args))
                                                    (%parse-number (third args)) (vw c)))))
                  ((string= key "Ke")
                   (setf (material-emission m) (vec3 (%parse-number (first args)) (%parse-number (second args))
                                                     (%parse-number (third args)))))
                  ((string= key "Ns") (setf (material-shininess m) (max 1.0 (%parse-number (first args)))))
                  ((or (string= key "d") (string= key "Tr"))
                   (let ((a (%parse-number (first args) 1.0)))
                     (when (string= key "Tr") (setf a (- 1 a)))
                     (setf (vw (material-color m)) a)
                     (when (< a 0.999) (setf (material-transparent m) t))))
                  ((string= key "map_Kd")
                   ;; the file name is the last word (options come before it)
                   (let ((file (car (last args))))
                     (when file
                       (setf (material-texture m)
                             (load-texture (if directory (merge-pathnames file directory) file)))))))))))))

;;; ---- OBJ ---------------------------------------------------------------------------------------------------------

(defun parse-obj-string (string &key materials (directory nil))
  "The meshes of the OBJ text STRING: a list of (name material-name mesh), a mesh for each object or group and
   material in turn.  Second value: the materials its mtllib lines named (loaded from DIRECTORY), by name, merged
   into MATERIALS if given."
  (let ((pos (make-array 0 :adjustable t :fill-pointer t))
        (nrm (make-array 0 :adjustable t :fill-pointer t))
        (uv (make-array 0 :adjustable t :fill-pointer t))
        (materials (or materials (make-hash-table :test 'equal)))
        (parts '()) (object "default") (material nil)
        (verts nil) (indices nil) (lookup nil) (missing-normals nil))
    (labels ((begin ()
               (setf verts (make-array 0 :element-type 'single-float :adjustable t :fill-pointer t)
                     indices (make-array 0 :element-type '(unsigned-byte 32) :adjustable t :fill-pointer t)
                     lookup (make-hash-table :test 'equal)
                     missing-normals nil))
             (finish ()
               (when (and verts (plusp (length indices)))
                 (let ((m (make-mesh :vertices (coerce verts '(simple-array single-float (*)))
                                     :indices (coerce indices '(simple-array (unsigned-byte 32) (*)))
                                     :name (if material (format nil "~A/~A" object material) object))))
                   (when missing-normals (recalculate-normals m))
                   (push (list object material m) parts)))
               (begin))
             (ref (s count)
               (let ((i (%parse-int s)))
                 (cond ((null i) nil) ((minusp i) (+ count i)) (t (1- i)))))
             (vertex (word)
               (let* ((s1 (position #\/ word)) (s2 (and s1 (position #\/ word :start (1+ s1))))
                      (vi (ref (subseq word 0 s1) (length pos)))
                      (ti (and s1 (ref (subseq word (1+ s1) s2) (length uv))))
                      (ni (and s2 (ref (subseq word (1+ s2)) (length nrm))))
                      (key (list vi ti ni)))
                 (or (gethash key lookup)
                     (let ((p (aref pos vi)) (n (and ni (aref nrm ni))) (u (and ti (aref uv ti))))
                       (unless n (setf missing-normals t))
                       (dolist (x (list (vx p) (vy p) (vz p)
                                        (if n (vx n) 0) (if n (vy n) 0) (if n (vz n) 0)
                                        (if u (vx u) 0) (if u (- 1 (vy u)) 0)))
                         (vector-push-extend (f x) verts))
                       (setf (gethash key lookup) (1- (floor (length verts) +vertex-floats+))))))))
      (begin)
      (dolist (line (%lines string))
        (let ((w (%words line)))
          (when w
            (let ((key (first w)) (args (rest w)))
              (cond ((string= key "v") (vector-push-extend (vec3 (%parse-number (first args)) (%parse-number (second args))
                                                                 (%parse-number (third args)))
                                                           pos))
                    ((string= key "vn") (vector-push-extend (vec3 (%parse-number (first args)) (%parse-number (second args))
                                                                  (%parse-number (third args)))
                                                            nrm))
                    ((string= key "vt") (vector-push-extend (vec2 (%parse-number (first args)) (%parse-number (second args) 0.0))
                                                            uv))
                    ((string= key "f")
                     (let ((ids (mapcar #'vertex args)))
                       (loop for (b c) on (rest ids) while c
                             do (vector-push-extend (first ids) indices)
                                (vector-push-extend b indices)
                                (vector-push-extend c indices))))
                    ((or (string= key "o") (string= key "g"))
                     (finish) (setf object (if args (format nil "~{~A~^ ~}" args) "default")))
                    ((string= key "usemtl")
                     (finish) (setf material (format nil "~{~A~^ ~}" args)))
                    ((string= key "mtllib")
                     (dolist (file args)
                       (let ((path (if directory (merge-pathnames file directory) file)))
                         (if (probe-file path)
                             (maphash (lambda (k v) (setf (gethash k materials) v))
                                      (parse-mtl-string (uiop:read-file-string path)
                                                        :directory (uiop:pathname-directory-pathname path)))
                             (warn "stage: no material library ~A" path))))))))))
      (finish)
      (values (nreverse parts) materials))))

(defun load-obj (path &key (material nil))
  "The OBJ at PATH as a prefab: a root object named for the file, a child for each object / group and material, each
   with a MESH-RENDERER.  MATERIAL, if given, is used where the file names none.  INSTANTIATE it into a scene."
  (multiple-value-bind (parts materials)
      (parse-obj-string (uiop:read-file-string path) :directory (uiop:pathname-directory-pathname path))
    (let ((root (make-game-object (or (pathname-name path) "obj") :scene nil)))
      (dolist (p parts root)
        (destructuring-bind (object mat mesh) p
          (let ((child (make-game-object (if mat (format nil "~A ~A" object mat) object) :scene nil :parent root)))
            (add-component child 'mesh-renderer
                           :mesh mesh
                           :material (or (and mat (gethash mat materials)) material (default-material)))))))))
