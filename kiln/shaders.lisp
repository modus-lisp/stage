;;;; shaders.lisp -- *SHADER-MSL* (kiln.lisp) once more, in Lisp: for a GPU whose KILN-GPU:GPU-LANGUAGE is :LISP (the
;;;; bare desk's, vessel's pc-kepler-gpu.lisp).  The functions are run once, by KILN-SHADER (vessel's shader.lisp),
;;;; which makes the GPU's instructions of what they ask for: a LET costs nothing, a loop is unrolled, both arms of
;;;; a CHOOSE are worked out.  Vectors are lists.  Constants as kiln.lisp says: 1 the frame's, 2 the object's.

(defpackage #:stage-shaders
  (:use #:cl #:kiln-shader)
  (:shadowing-import-from #:kiln-shader #:+ #:- #:* #:/ #:min #:max #:abs #:floor #:sqrt #:sin #:cos #:< #:> #:<= #:>=)
  (:export #:*shader-lisp*))

(in-package #:stage-shaders)

(defmacro frame (word &optional (count 1)) `(uniform 1 ,word ,count))
(defmacro object (word &optional (count 1)) `(uniform 2 ,word ,count))

;;; A vertex shader answers its position and then, one number after another: world 0, normal 3, uv 6, colour 8

(defun %vertex (id)
  "Vertex ID's position on the screen and in the world, its normal and its u, v as they are."
  (let* ((at (* 8 id)) (world (transform (object 0 :matrix) (vec (fetch 0 at 3) 1.0))))
    (values (transform (frame 0 :matrix) world) (part world 0 1 2) (fetch 0 (+ at 3) 3) (fetch 0 (+ at 6) 2))))

(defun surface-vertex (id)
  (multiple-value-bind (position world normal uv) (%vertex id)
    (vec position world (part (transform (object 16 :matrix) (vec normal 0.0)) 0 1 2)
         (+ (* uv (object 44 2)) (object 46 2)) '(1.0 1.0 1.0 1.0))))

(defun particle-vertex (id)
  "Its colour in the normal, its alpha in u (u + 2 * round(alpha * 255)), as particles.lisp packs them."
  (multiple-value-bind (position world color uv) (%vertex id)
    (let ((a (floor (* 0.5 (part uv 0)))))
      (vec position world '(0.0 0.0 1.0) (- (part uv 0) (* 2.0 a)) (part uv 1) color (/ a 255.0)))))

(defun fogged (world color)
  (let ((k (clamp (/ (- (magnitude (- world (frame 16 3))) (frame 24)) (max 1e-6 (- (frame 25) (frame 24)))) 0.0 1.0)))
    (mix color (frame 28 3) (choose (< (frame 26) 0.5) 0.0 k))))

(defun lit (world n base)
  (let ((v (normalize (- (frame 16 3) world))) (c (* (frame 20 3) base)))
    (dotimes (i 4 c)
      (let* ((at (cl:+ 32 (cl:* 12 i))) (kind (frame (cl:+ at 3))) (toward (- (frame (cl:+ at 8) 3)))
             (d (- (frame at 3) world)) (far (magnitude d)) (near (clamp (- 1.0 (/ far (frame (cl:+ at 7)))) 0.0 1.0))
             (l (choose (< kind 0.5) toward (choose (> far 1e-6) (/ d far) '(0.0 1.0 0.0))))
             (edge (frame (cl:+ at 11)))
             (spot (choose (> kind 1.5) (smoothstep edge (+ edge (* 0.2 (- 1.0 edge))) (dot l toward)) 1.0))
             (atten (choose (< kind 0.5) 1.0 (* near near spot)))
             (ndl (dot n l)) (h (normalize (+ l v)))
             (spec (* (object 40) (power (max (dot n h) 1e-6) (object 41)))))
        (setq c (choose (both (> (frame 23) (cl:+ i 0.5)) (> ndl 0.0))
                        (+ c (* atten (frame (cl:+ at 4) 3) (+ (* base ndl) spec)))
                        c))))))

(defun %texel (in) (* (sample 0 (part in 6 7)) (object 32 4)))

(defun lit-fragment (in)
  (let* ((texel (%texel in)) (n (normalize (part in 3 4 5)))
         (n (choose (both (opposite (front-facing)) (> (object 42) 0.5)) (- n) n)) (world (part in 0 1 2)))
    (vec (fogged world (+ (lit world n (part texel 0 1 2)) (object 36 3))) (part texel 3))))

(defun unlit-fragment (in)
  (let ((texel (%texel in))) (vec (fogged (part in 0 1 2) (+ (part texel 0 1 2) (object 36 3))) (part texel 3))))

(defun particle-fragment (in) (* (%texel in) (part in 8 9 10 11)))

(defun line-vertex (id)
  "A segment's quad, widened on the screen: vertex ID of its six."
  (let* ((seg (quotient id 6)) (corner (- id (* 6 seg))) (m (object 0 :matrix)) (near 1e-3) (half (object 41 2))
         (a (transform m (vec (fetch 0 (* 6 seg) 3) 1.0))) (b (transform m (vec (fetch 0 (+ (* 6 seg) 3) 3) 1.0)))
         (aw (part a 3)) (bw (part b 3)) (a-behind (< aw near)) (b-behind (< bw near))
         ;; an end behind the eye is brought to where the segment passes it
         (a* (choose a-behind (mix a b (/ (- near aw) (- bw aw))) a)) (b* (choose b-behind (mix b a (/ (- near bw) (- aw bw))) b))
         (d (- (* (/ (part b* 0 1) (part b* 3)) half) (* (/ (part a* 0 1) (part a* 3)) half))) (len (magnitude d))
         (d (choose (> len 1e-6) (/ d len) '(1.0 0.0)))
         (aside (* (vec (- (part d 1)) (part d 0)) (object 40)))
         (q (choose (either (is corner 2) (> corner 3)) b* a*))
         (side (choose (either (is corner 1) (is corner 2) (is corner 4)) 1.0 -1.0)))
    (choose (both a-behind b-behind) '(0.0 0.0 -1.0 1.0)
            (vec (+ (part q 0 1) (* (/ (* aside side) half) (part q 3))) (part q 2 3)))))

(defun line-fragment (in) (declare (ignore in)) (object 32 4))

(defparameter *shader-lisp*
  '(("surface_vertex" . surface-vertex) ("particle_vertex" . particle-vertex) ("line_vertex" . line-vertex)
    ("lit_fragment" . lit-fragment) ("unlit_fragment" . unlit-fragment) ("particle_fragment" . particle-fragment)
    ("line_fragment" . line-fragment)))

(setf stage-kiln:*shader-lisp* *shader-lisp*)
