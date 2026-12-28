;;;; shaders-test.lisp -- kiln/shaders.lisp's programs worked out as numbers, against raster.lisp's, which compute the
;;;; same; and made a Kepler card's, to see that they fit.  Wants vessel's shader language:
;;;;
;;;;   sbcl --script test/shaders-test.lisp [VESSEL/src]          (modus --script too; the default is ../vessel/src)

(require :asdf)
(defvar *here* (directory-namestring (or *load-truename* *default-pathname-defaults*)))
(defvar *vessel* (or (second (member "--vessel" (uiop:command-line-arguments) :test #'equal)) (concatenate 'string *here* "../../vessel/src/")))
(dolist (d '("../" "../../json-simple/")) (push (pathname (concatenate 'string *here* d)) asdf:*central-registry*))
(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "stage")
  (dolist (f '("shader" "pc-kepler-asm" "pc-kepler-shader")) (load (concatenate 'string *vessel* f ".lisp")))
  (load (concatenate 'string *here* "check.lisp")) (load (concatenate 'string *here* "kiln-stub.lisp"))
  (load (concatenate 'string *here* "../kiln/kiln.lisp")) (load (concatenate 'string *here* "../kiln/shaders.lisp")))

(in-package #:stage)

(defvar *bad* 0)
(defun agree (what got want &optional (off 1e-3))
  (unless (every (lambda (a b) (<= (abs (- a b)) (* off (max 1.0 (abs b))))) got want)
    (incf *bad*) (format t "WRONG ~A: ~S, not ~S~%" what got want)))

(defmacro as-a-gpu (form)
  "FORM where a division by zero answers an infinity, as a GPU's does."
  #+sbcl `(sb-int:with-float-traps-masked (:divide-by-zero :invalid :overflow :inexact) ,form)
  #-sbcl form)

(defun worked-out (shader argument frame object &key (front t) vertices (texel '(1.0 1.0 1.0 1.0)) (id 0))
  "What SHADER answers, in numbers; ARGUMENT :VERTEX, or what a fragment is given."
  (as-a-gpu (kiln-shader:with-shader ()
    (kiln-shader:shader-value
     (funcall (cdr (assoc shader stage-kiln:*shader-lisp* :test #'equal))
              (if (eq argument :vertex) (kiln-shader:vertex-number) (kiln-shader:varying 0 (length argument))))
     (lambda (op &rest args)
       (ecase op (:uniform (aref (ecase (first args) (1 frame) (2 object)) (second args)))
         (:fetch (aref vertices (second args))) (:sample texel) (:varying (elt argument (first args))) (:vertex-number id) (:front-facing front)))))))

(defun rnd (a b) (+ a (random (- b a))))

(defun test-frame (lights fog)
  (let ((f (make-frame)))
    (setf (frame-eye f) (vec3 1 2 5) (frame-ambient f) (vec3 0.1 0.12 0.15) (frame-lights f) lights (frame-fog f) fog)
    f))
(defun test-light (kind) (make-frame-light :kind kind :position (vec3 (rnd -3.0 3.0) (rnd 1.0 4.0) (rnd -3.0 3.0)) :color (vec3 0.8 0.7 1.1) :range 9.0
                                       :direction (vnormalize (vec3 0.2 -1 0.1)) :spot-cos 0.6))

(progn
  (dotimes (i 60)
    (let* ((frame (test-frame (subseq (list (test-light :directional) (test-light :point) (test-light :spot) (test-light :point)) 0 (mod i 5))
                              (and (oddp i) (list 2.0 12.0 (vec3 0.5 0.6 0.7)))))
           (material (make-material :color '(0.9 0.5 0.3) :specular 0.5 :shininess 24 :emission '(0.02 0.0 0.05) :cull (if (evenp (floor i 5)) :none :back)))
           (world (vec3 (rnd -2.0 2.0) (rnd -1.0 1.0) (rnd -2.0 2.0))) (n (vnormalize (vec3 (rnd -1.0 1.0) (rnd 0.1 1.0) (rnd -1.0 1.0))))
           (constants (stage-kiln::%frame-constants frame (mat4-identity))) (object (stage-kiln::%mesh-constants (mat4-identity) material))
           (in (concatenate 'list world (v* n 2.0) '(0.0 0.0 1.0 1.0 1.0 1.0))))
      (dolist (front '(t nil))
        (agree (list i :lit front) (worked-out "lit_fragment" in constants object :front front)
              (append (multiple-value-list (shade-lit frame material world (if (or front (oddp (floor i 5))) n (vneg n)) 0.9 0.5 0.3)) '(1.0))))
      (agree (list i :unlit) (worked-out "unlit_fragment" in constants object)
            (append (multiple-value-list (%fogged frame world 0.92 0.5 0.35)) '(1.0))))))

(let* ((model (mat4* (mat4-translation (vec3 1 2 3)) (mat4-rotation (quat-euler 0.3 0.5 0.7)))) (view (mat4-perspective 1.0 1.6 0.1 100.0))
       (vertices (vector 9.0 9.0 9.0 9.0 9.0 9.0 9.0 9.0  0.5 -0.5 -8.0  0.0 0.6 0.8  0.25 0.75))
       (object (stage-kiln::%mesh-constants model (make-material :tiling (vec2 2 3) :offset (vec2 0.5 0.0)))) (constants (stage-kiln::%frame-constants (test-frame nil nil) view))
       (world (mat4-point model (vec3 0.5 -0.5 -8.0))) (out (worked-out "surface_vertex" :vertex constants object :vertices vertices :id 1)))
  (flet ((clip (m p) (loop for r below 4 collect (+ (aref m (+ 12 r)) (loop for c below 3 sum (* (aref m (+ (* 4 c) r)) (elt p c)))))))
    (agree :position (subseq out 0 4) (clip view world))
    (agree :world (subseq out 4 7) world)
    (agree :normal (subseq out 7 10) (coerce (v- (mat4-point model (vec3 0.0 0.6 0.8)) (vec3 1 2 3)) 'list))
    (agree :uv (subseq out 10) '(1.0 2.25 1.0 1.0 1.0 1.0))
    (let ((out (worked-out "particle_vertex" :vertex constants object :id 0 :vertices (vector 0.0 0.0 0.0 0.2 0.4 0.6 (+ 0.25 (* 2.0 51)) 0.5))))
      (agree :particle (subseq out 10) '(0.25 0.5 0.2 0.4 0.6 0.2)))
    ;; a line 4 pixels wide over a view of 400 x 200, in clip space already
    (let* ((object (stage-kiln::%floats-of (mat4-identity) (mat4-identity) (vec4 1 1 1 1) (vec4 0 0 0 0) 2.0 200.0 100.0 0.0 (vec4 1 1 0 0))) (points (vector -0.5 0.0 0.5 0.5 0.0 0.5))
           (corners (loop for id below 6 collect (worked-out "line_vertex" :vertex constants object :vertices points :id id))))
      (agree :line (loop for c in corners append (list (* 200 (first c)) (* 100 (second c)))) '(-100 -2 -100 2 100 2 -100 -2 100 2 100 -2)))))

;; as a card's programs
(loop for (name v f) in stage-kiln::*programs*
      do (flet ((shader (n) (cdr (assoc n stage-kiln:*shader-lisp* :test #'equal))))
           (kiln-shader:with-shader ()
             (let* ((out (funcall (shader v) (kiln-shader:vertex-number))) (n (- (length out) 4)))
               (loop for (stage roots) in (list (list :vertex out) (list :fragment (funcall (shader f) (kiln-shader:varying 0 n))))
                     do (multiple-value-bind (code registers) (cl-user::nvs-compile roots stage)
                          (format t "~(~A ~A~): ~D instructions, ~D registers~%" name stage (length code) registers)))))))
(format t "~:[~D WRONG~;ok~*~]~%" (zerop *bad*) *bad*)
(uiop:quit (if (zerop *bad*) 0 1))
