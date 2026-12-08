;;;; cli.lisp -- bin/stage: a model or the playground drawn into a picture by the software rasterizer.
;;;;
;;;;   bin/stage render duck.glb                    duck.ppm, 640x360, the model framed from the front and above
;;;;   bin/stage render scene.obj out.ppm --size 1280x720 --yaw 30
;;;;   bin/stage render playground --frames 120     the demo, two seconds in
;;;;
;;;; MAIN takes the argument list and returns the exit code (0, 1 on failure, 2 on a bad argument); it never quits.

(defpackage #:stage-cli
  (:use #:cl #:stage)
  (:export #:main #:render-file))

(in-package #:stage-cli)

(defparameter *usage* "usage: stage render INPUT [OUTPUT] [--size WxH] [--frames N] [--yaw DEGREES] [--pitch DEGREES]

Draw INPUT with stage's software rasterizer and write the picture as a PPM: OUTPUT, or INPUT's name with .ppm.
INPUT is a glTF (.gltf, .glb) or OBJ (.obj) model, framed from the front and above and lit by a sun, or
`playground', stage's demo scene, from its player's eye, or `gpu-check', the scene to compare with kiln's GPU.

options:
  --size WxH        the picture's size (default 640x360)
  --frames N        run the scene N frames (at 60 a second) before drawing: animations and physics move (default 0)
  --yaw DEGREES     turn the model's camera around it (default 25)
  --pitch DEGREES   and above it (default 20)
  -h, --help        this

environment:
  LISP              the Lisp bin/stage runs on (default: sbcl)
")

(define-condition usage-error (error) ((message :initarg :message :reader usage-message))
  (:report (lambda (c s) (write-string (usage-message c) s))))

(defun %bad (fmt &rest args) (error 'usage-error :message (apply #'format nil fmt args)))

(defun %int (s what)
  (let ((n (and s (ignore-errors (parse-integer s)))))
    (unless (and n (plusp n)) (%bad "stage: ~A wants a positive whole number, not ~S" what s))
    n))

(defun %num (s what)
  (let ((n (and s (let ((*read-eval* nil)) (ignore-errors (read-from-string s))))))
    (unless (realp n) (%bad "stage: ~A wants a number, not ~S" what s))
    n))

(defun %frame-model (yaw pitch)
  "A camera and a sun looking at everything drawn in the scene, from YAW and PITCH (radians)."
  (let ((bounds nil))
    (dolist (r (find-objects-of-type 'renderer))
      (setf bounds (aabb-merge bounds (renderer-bounds r))))
    (let* ((bounds (or bounds (make-aabb (vec3 -1 -1 -1) (vec3 1 1 1))))
           (center (aabb-center bounds))
           (radius (max 1e-3 (vlength (aabb-extents bounds))))
           (distance (/ (* 1.15 radius) (sin (rad 25))))
           (dir (quat-rotate (quat-euler (- pitch) yaw 0) (vec3 0 0 1)))
           (cam (make-game-object "Camera" :position (v+ center (v* dir distance)) :tag "MainCamera")))
      (look-at cam center)
      (add-component cam 'camera :fov (rad 50) :near (/ distance 100) :far (* distance 10))
      (let ((sun (make-game-object "Sun")))
        (setf (world-rotation sun) (quat-look-rotation (vec3 -0.4 -1.0 -0.6)))
        (add-component sun 'light :intensity 1.0)))))

(defun render-file (input output &key (width 640) (height 360) (frames 0) (yaw (rad 25)) (pitch (rad 20)))
  "Draw INPUT (a .gltf / .glb / .obj path, or \"playground\") into the PPM OUTPUT.  Returns OUTPUT."
  (let ((*input* (stage::%make-input)))
    (if (member input '("playground" "gpu-check") :test #'string-equal)
        (progn (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system "stage/demo"))
               (if (string-equal input "playground")
                   (uiop:symbol-call '#:stage-demo '#:make-playground)
                   (uiop:symbol-call '#:stage-demo '#:gpu-check-scene)))
        (let ((type (string-downcase (or (pathname-type input) ""))))
          (unless (probe-file input) (error "stage: no file ~A" input))
          (make-scene (pathname-name input) :clear-color (vec3 0.2 0.22 0.26))
          (let ((root (cond ((member type '("gltf" "glb") :test #'string=) (load-gltf input))
                            ((string= type "obj") (load-obj input))
                            (t (%bad "stage: ~A is not a .gltf, .glb or .obj" input)))))
            (instantiate root)
            (%frame-model yaw pitch))))
    (when (plusp frames)
      (run-scene *scene* :platform (make-headless-platform :frames frames)))
    (let ((b (make-raster-backend width height)))
      (render-scene b)
      (write-ppm b output))
    output))

(defun main (args)
  "bin/stage: ARGS, the command line; returns the exit code."
  (handler-case
      (let ((width 640) (height 360) (frames 0) (yaw 25) (pitch 20) (positional '()))
        (when (intersection args '("-h" "--help") :test #'string=)
          (write-string *usage*) (return-from main 0))
        (loop while args
              do (let ((a (pop args)))
                   (cond ((string= a "--size")
                          (let* ((s (or (pop args) "")) (x (position #\x s)))
                            (unless x (%bad "stage: --size wants WxH, not ~S" s))
                            (setf width (%int (subseq s 0 x) "--size") height (%int (subseq s (1+ x)) "--size"))))
                         ((string= a "--frames") (setf frames (%int (pop args) "--frames")))
                         ((string= a "--yaw") (setf yaw (%num (pop args) "--yaw")))
                         ((string= a "--pitch") (setf pitch (%num (pop args) "--pitch")))
                         ((and (> (length a) 1) (char= (char a 0) #\-)) (%bad "stage: unknown option ~A" a))
                         (t (push a positional)))))
        (setf positional (nreverse positional))
        (unless (equal (first positional) "render") (%bad "stage: what to do? (render)"))
        (unless (<= 2 (length positional) 3) (%bad "stage: render wants INPUT and maybe OUTPUT"))
        (let* ((input (second positional))
               (output (or (third positional)
                           (if (member input '("playground" "gpu-check") :test #'string-equal)
                               (concatenate 'string (string-downcase input) ".ppm")
                               (namestring (make-pathname :type "ppm" :defaults input))))))
          (render-file input output :width width :height height :frames frames :yaw (rad yaw) :pitch (rad pitch))
          (format t "~&stage: wrote ~A (~Dx~D)~%" output width height)
          0))
    (usage-error (e) (format *error-output* "~A~%~%~A" e *usage*) 2)
    (error (e) (format *error-output* "~&~A~%" e) 1)))
