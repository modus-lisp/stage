(in-package #:stage-test)

(defun %temp-dir ()
  (let ((d (merge-pathnames (format nil "stage-test-~D/" (random 1000000 (make-random-state t)))
                            (uiop:temporary-directory))))
    (ensure-directories-exist d)
    d))

(defun %write-text (path text)
  (with-open-file (out path :direction :output :if-exists :supersede) (write-string text out)) path)

(defun %write-octets (path octets)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence octets out))
  path)

(deftest obj-files
  (let ((parts (parse-obj-string (format nil "# a quad~%o Quad~%v 0 0 0~%v 1 0 0~%v 1 1 0~%v 0 1 0~%~
                                              vt 0 0~%vt 1 0~%vt 1 1~%vt 0 1~%vn 0 0 1~%~
                                              f -4/-4/1 -3/-3/1 -2/-2/1 -1/-1/1~%"))))
    (check (= 1 (length parts)))
    (destructuring-bind (name material mesh) (first parts)
      (check (equal name "Quad"))
      (check (null material))
      (check (= 4 (mesh-vertex-count mesh)))
      (check (equalp (mesh-indices mesh) #(0 1 2 0 2 3)))
      (check-near (mesh-position mesh 2) (vec3 1 1 0))
      (check-near (mesh-normal mesh 0) (vec3 0 0 1))
      (check-near (mesh-uv mesh 3) (vec2 0 0) )          ; v flipped: OBJ's (0 1) is the top-left
      (check-near (mesh-uv mesh 0) (vec2 0 1))))
  ;; no normals: made from the faces
  (let ((m (third (first (parse-obj-string (format nil "v 0 0 0~%v 1 0 0~%v 0 1 0~%f 1 2 3~%"))))))
    (check-near (mesh-normal m 0) (vec3 0 0 1)))
  (let ((mats (parse-mtl-string (format nil "newmtl red~%Kd 1 0 0~%d 0.5~%newmtl glow~%Ke 2 2 2~%"))))
    (check-near (material-color (gethash "red" mats)) (vec4 1 0 0 0.5))
    (check (material-transparent (gethash "red" mats)))
    (check-near (material-emission (gethash "glow" mats)) (vec3 2 2 2)))
  ;; a file with a material library, as a prefab
  (let ((dir (%temp-dir)))
    (%write-text (merge-pathnames "box.mtl" dir) (format nil "newmtl blue~%Kd 0 0 1~%"))
    (%write-text (merge-pathnames "box.obj" dir)
                 (format nil "mtllib box.mtl~%v 0 0 0~%v 1 0 0~%v 0 1 0~%v 0 0 1~%g tri~%usemtl blue~%f 1 2 3~%~
                              g other~%f 1 3 4~%"))
    (let* ((root (load-obj (merge-pathnames "box.obj" dir))) (kids (children root)))
      (check (null (scene-of root)) "a prefab")
      (check (= 2 (length kids)))
      (let ((r (get-component (first kids) 'mesh-renderer)))
        (check r)
        (check-near (material-color (mesh-renderer-material r)) (vec4 0 0 1 1))))
    (uiop:delete-directory-tree dir :validate t)))

;;; ---- a tiny glTF, made here --------------------------------------------------------------------------------------

(defun %single-bits (x)
  (let ((x (float x 1.0)))
    (if (zerop x)
        0
        (multiple-value-bind (m e s) (integer-decode-float x)
          (logior (if (minusp s) (ash 1 31) 0) (ash (+ e 150) 23) (logand m #x7FFFFF))))))

(defun %octets (&rest parts)
  "Little-endian bytes: (:f x) a float, (:u16 x), (:u32 x), (:pad n)."
  (let ((out '()))
    (dolist (p parts)
      (destructuring-bind (kind x) p
        (ecase kind
          (:f (let ((b (%single-bits x))) (dotimes (i 4) (push (ldb (byte 8 (* 8 i)) b) out))))
          (:u16 (dotimes (i 2) (push (ldb (byte 8 (* 8 i)) x) out)))
          (:u32 (dotimes (i 4) (push (ldb (byte 8 (* 8 i)) x) out)))
          (:pad (dotimes (i x) (push 0 out))))))
    (coerce (nreverse out) '(simple-array (unsigned-byte 8) (*)))))

(defun %base64 (octets)
  (let ((chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (out)
      (loop for i from 0 below (length octets) by 3
            do (let* ((n (min 3 (- (length octets) i)))
                      (v (logior (ash (aref octets i) 16)
                                 (ash (if (> n 1) (aref octets (+ i 1)) 0) 8)
                                 (if (> n 2) (aref octets (+ i 2)) 0))))
                 (dotimes (k 4)
                   (write-char (if (<= k n) (char chars (ldb (byte 6 (- 18 (* 6 k))) v)) #\=) out)))))))

(defun %gltf-bin ()
  (%octets '(:f 0) '(:f 0) '(:f 0)  '(:f 1) '(:f 0) '(:f 0)  '(:f 0) '(:f 1) '(:f 0)     ; 0: positions
           '(:u16 0) '(:u16 1) '(:u16 2) '(:pad 2)                                     ; 36: indices
           '(:f 0) '(:f 1)                                                             ; 44: times
           '(:f 0) '(:f 0) '(:f 0)  '(:f 0) '(:f 5) '(:f 0)))                          ; 52: translations

(defun %gltf-json (buffer-json)
  (format nil "{\"asset\":{\"version\":\"2.0\"},\"scene\":0,\"scenes\":[{\"nodes\":[0]}],
\"nodes\":[{\"name\":\"Parent\",\"translation\":[1,0,0],\"children\":[1]},{\"name\":\"Tri\",\"mesh\":0}],
\"meshes\":[{\"name\":\"tri\",\"primitives\":[{\"attributes\":{\"POSITION\":0},\"indices\":1,\"material\":0}]}],
\"materials\":[{\"name\":\"red\",\"pbrMetallicRoughness\":{\"baseColorFactor\":[1,0,0,1]},\"doubleSided\":true}],
\"buffers\":[~A],
\"bufferViews\":[{\"buffer\":0,\"byteOffset\":0,\"byteLength\":36},{\"buffer\":0,\"byteOffset\":36,\"byteLength\":6},
 {\"buffer\":0,\"byteOffset\":44,\"byteLength\":8},{\"buffer\":0,\"byteOffset\":52,\"byteLength\":24}],
\"accessors\":[{\"bufferView\":0,\"componentType\":5126,\"count\":3,\"type\":\"VEC3\",\"min\":[0,0,0],\"max\":[1,1,0]},
 {\"bufferView\":1,\"componentType\":5123,\"count\":3,\"type\":\"SCALAR\"},
 {\"bufferView\":2,\"componentType\":5126,\"count\":2,\"type\":\"SCALAR\"},
 {\"bufferView\":3,\"componentType\":5126,\"count\":2,\"type\":\"VEC3\"}],
\"animations\":[{\"name\":\"rise\",\"channels\":[{\"sampler\":0,\"target\":{\"node\":1,\"path\":\"translation\"}}],
 \"samplers\":[{\"input\":2,\"output\":3,\"interpolation\":\"LINEAR\"}]}]}" buffer-json))

(defun %glb (json bin)
  (let* ((j (map '(vector (unsigned-byte 8)) #'char-code json))
         (jpad (mod (- (length j)) 4)) (bpad (mod (- (length bin)) 4))
         (jlen (+ (length j) jpad)) (blen (+ (length bin) bpad))
         (total (+ 12 8 jlen 8 blen))
         (out (make-array total :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace out (%octets (list :u32 #x46546C67) '(:u32 2) (list :u32 total) (list :u32 jlen) (list :u32 #x4E4F534A)))
    (replace out j :start1 20)
    (fill out 32 :start (+ 20 (length j)) :end (+ 20 jlen))
    (replace out (%octets (list :u32 blen) (list :u32 #x004E4942)) :start1 (+ 20 jlen))
    (replace out bin :start1 (+ 28 jlen))
    out))

(defun %check-gltf (root clips)
  (check (null (scene-of root)))
  (let* ((parent (find-child root "Parent")) (tri (find-child root "Parent/Tri"))
         (r (and tri (get-component tri 'mesh-renderer))))
    (check parent) (check tri) (check r)
    (check-near (local-position parent) (vec3 1 0 0))
    (when r
      (let ((m (mesh-renderer-mesh r)))
        (check (= 3 (mesh-vertex-count m)))
        (check (equalp (mesh-indices m) #(0 1 2)))
        (check-near (mesh-position m 2) (vec3 0 1 0))
        (check-near (mesh-normal m 0) (vec3 0 0 1)))
      (check-near (material-color (mesh-renderer-material r)) (vec4 1 0 0 1))
      (check (eq (material-cull (mesh-renderer-material r)) :none)))
    (check (= 1 (length clips)))
    (check (equal (clip-name (first clips)) "rise"))
    ;; live: the clip plays by itself and lifts the triangle
    (let* ((*scene* (make-scene "g")) (copy (instantiate root)))
      (scene-step *scene* 0.0)
      (dotimes (i 5) (scene-step *scene* 0.1))
      (check-near (local-position (find-child copy "Parent/Tri")) (vec3 0 2.5 0) 0.01)
      (check-near (world-position (find-child copy "Parent/Tri")) (vec3 1 2.5 0) 0.01))))

(deftest gltf-files
  (let* ((dir (%temp-dir)) (bin (%gltf-bin)))
    ;; .gltf with the buffer in a data: URI
    (let ((path (%write-text (merge-pathnames "tri.gltf" dir)
                             (%gltf-json (format nil "{\"byteLength\":~D,\"uri\":\"data:application/octet-stream;base64,~A\"}"
                                                 (length bin) (%base64 bin))))))
      (multiple-value-bind (root clips meshes materials) (load-gltf path)
        (check (= 1 (length meshes)))
        (check (= 1 (length materials)))
        (%check-gltf root clips)))
    ;; .gltf beside a .bin
    (%write-octets (merge-pathnames "tri.bin" dir) bin)
    (let ((path (%write-text (merge-pathnames "tri2.gltf" dir)
                             (%gltf-json (format nil "{\"byteLength\":~D,\"uri\":\"tri.bin\"}" (length bin))))))
      (multiple-value-bind (root clips) (load-gltf path) (%check-gltf root clips)))
    ;; .glb
    (let ((path (%write-octets (merge-pathnames "tri.glb" dir)
                               (%glb (%gltf-json (format nil "{\"byteLength\":~D}" (length bin))) bin))))
      (multiple-value-bind (root clips) (load-gltf path) (%check-gltf root clips)))
    (uiop:delete-directory-tree dir :validate t)))
