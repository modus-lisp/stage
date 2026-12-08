;;;; gpu-check.lisp -- one picture of what kiln's GPU draws for stage that the playground does not show plainly, to
;;;; look at beside the software rasterizer's picture of the same scene:
;;;;
;;;;   left      a 4x4 texture, NEAREST and CLAMPED (sharp squares, the edge pixels stretched past 0..1), on a quad
;;;;   middle    a sphere of 300 x 150 segments (45451 vertices) and one of 400 x 200 (80601: 32-bit indices)
;;;;   right     an ADDITIVE burst of particles over a dark quad (they brighten it; alpha would darken)
;;;;   corners   two more cameras: top right with its own clear colour, bottom left clearing depth only
;;;;
;;;;   (stage-demo::gpu-check-scene)                 the scene, made current
;;;;   STAGE_SCENE=gpu-check modus.exe --script stage\demo\windows.lisp     on Windows (VESSEL_SNAPSHOT: a picture)
;;;;   bin/stage render gpu-check                    the rasterizer's

(in-package #:stage-demo)

(defun gpu-check-scene ()
  (let ((scene (make-scene "GPU check" :ambient (vec3 0.3 0.3 0.35) :clear-color (vec3 0.15 0.17 0.2))))
    (let ((cam (make-game-object "Camera" :position (vec3 0 0 6) :tag "MainCamera")))
      (add-component cam 'camera :fov (rad 50)))
    (let ((sun (make-game-object "Sun")))
      (setf (world-rotation sun) (quat-look-rotation (vec3 -0.3 -0.5 -1)))
      (add-component sun 'light))
    ;; NEAREST, CLAMPED: 4x4 squares, the texture coordinates running -0.5..1.5
    (let* ((tex (texture-from-function 4 4 (lambda (x y) (if (oddp (+ x y)) (values 240 240 240) (values (* 60 x) 40 (* 60 y))))
                                       :filter :nearest :wrap :clamp))
           (q (create-primitive :quad :position (vec3 -2.6 0 0) :scale 1.8 :collider nil
                                      :material (make-material :shader :unlit :texture tex :tiling (vec2 2 2)
                                                               :offset (vec2 -0.5 -0.5) :cull :none))))
      (setf (name q) "Nearest"))
    ;; 32-BIT INDICES
    (let ((small (make-game-object "Sphere 16-bit" :position (vec3 -0.1 0.9 0)))
          (big (make-game-object "Sphere 32-bit" :position (vec3 -0.1 -0.9 0))))
      (add-component small 'mesh-renderer :mesh (sphere-mesh :radius 0.75 :segments 300 :rings 150)
                                          :material (make-material :color '(0.3 0.6 1.0) :specular 0.5))
      (add-component big 'mesh-renderer :mesh (sphere-mesh :radius 0.75 :segments 400 :rings 200)
                                        :material (make-material :color '(1.0 0.6 0.2) :specular 0.5)))
    ;; ADDITIVE: a burst over a dark quad
    (create-primitive :quad :position (vec3 2.3 0 -0.5) :scale 2 :collider nil
                            :material (make-material :shader :unlit :color '(0.05 0.05 0.1)))
    (let ((burst (make-game-object "Burst" :position (vec3 2.3 0 0))))
      (add-component burst 'particle-system :rate 0 :looping nil :play-on-awake nil :lifetime 100 :speed 0 :size 0.5
                                            :shape '(:sphere 0.6) :additive t
                                            :colors (list (list 0 (vec4 0.5 0.3 0.1 1)) (list 1 (vec4 0.5 0.3 0.1 1))))
      (start-routine burst (seq (wait-frames 1) (call (lambda () (emit (get-component burst 'particle-system) 40))))))
    ;; TWO MORE CAMERAS
    (let ((top (make-game-object "Top right" :position (vec3 0 0 4))))
      (add-component top 'camera :depth 1 :viewport (vec4 0.7 0.05 0.25 0.3) :clear-color (vec3 0.5 0.1 0.1)))
    (let ((bottom (make-game-object "Bottom left" :position (vec3 0 0 9))))
      (add-component bottom 'camera :depth 2 :viewport (vec4 0.02 0.65 0.3 0.3) :clear :depth))
    scene))
