(in-package #:stage-test)

(defun rgb-at (b x y) (multiple-value-bind (r g bl) (raster-pixel b x y) (list r g bl)))
(defun reddish (c) (and (> (first c) 100) (< (second c) 60) (< (third c) 60)))
(defun greenish (c) (and (> (second c) 100) (< (first c) 60) (< (third c) 60)))

(defun simple-scene ()
  (let ((*scene* (make-scene "render")))
    (setf (scene-clear-color *scene*) (vec3 0 0 1))
    (let ((cam (make-game-object "Camera" :position (vec3 0 0 5) :tag "MainCamera")))
      (add-component cam 'camera))
    (let ((sun (make-game-object "Sun")))
      (setf (world-rotation sun) (quat-look-rotation (vec3 0 0 -1)))
      (add-component sun 'light :intensity 1.0))
    *scene*))

(deftest raster-basics
  (let* ((*scene* (simple-scene))
         (cube (create-primitive :cube :material (make-material :color '(1 0 0) :specular 0))))
    (declare (ignore cube))
    (let ((b (make-raster-backend 64 48)))
      (render-scene b)
      (check (reddish (rgb-at b 32 24)) "the cube in the middle")
      (check (equal (rgb-at b 1 1) '(0 0 255)) "the clear colour in the corner")
      (check (= 1 (getf (render-stats) :drawn)))
      ;; a green sphere in front hides the cube's middle
      (create-primitive :sphere :position (vec3 0 0 2) :scale 0.5
                                :material (make-material :shader :unlit :color '(0 1 0)))
      (render-scene b)
      (check (greenish (rgb-at b 32 24)) "nearer wins the depth test")
      ;; something behind the camera is culled
      (create-primitive :cube :position (vec3 0 0 20))
      (render-scene b)
      (check (= 1 (getf (render-stats) :culled))))))

(deftest raster-lighting
  (let* ((*scene* (simple-scene)) (mat (make-material :color '(1 1 1) :specular 0)))
    (create-primitive :cube :material mat)
    (setf (scene-ambient *scene*) (vec3 0 0 0))
    (let ((b (make-raster-backend 32 32)) (sun (get-component (find-object "Sun") 'light)))
      ;; light travelling -Z, as the camera looks: the face toward the camera is lit fully
      (render-scene b)
      (check (> (first (rgb-at b 16 16)) 240))
      ;; turned round, travelling +Z toward the camera: that face is in shadow, and with no ambient, black
      (setf (world-rotation sun) (quat-look-rotation (vec3 0 0 1)))
      (render-scene b)
      (check (< (first (rgb-at b 16 16)) 10))
      ;; emission adds light of its own
      (setf (light-intensity sun) 0 (material-emission mat) (vec3 0 0.5 0))
      (render-scene b)
      (check (< 100 (second (rgb-at b 16 16)) 150)))))

(deftest raster-transparency-and-lines
  (let ((*scene* (simple-scene)))
    (setf (scene-clear-color *scene*) (vec3 0 0 0))
    (create-primitive :quad :material (make-material :shader :unlit :color '(1 1 1 0.5) :transparent t))
    (let ((b (make-raster-backend 32 32)))
      (render-scene b)
      (check (< 120 (first (rgb-at b 16 16)) 135) "half white over black")
      (let ((l (make-game-object "Line")))
        (add-component l 'line-renderer :points (list (vec3 -3 1 0) (vec3 3 1 0)) :color '(1 0 0 1) :width 3))
      (render-scene b)
      ;; y = 1 at distance 5 with a 60 degree view: 16 - 16 * 1 / (5 tan 30) = about 10.5
      (check (reddish (rgb-at b 4 10)) "the line across"))))

(deftest cameras-and-picking
  (let* ((*scene* (simple-scene)) (cam (main-camera)))
    (check (eq (game-object-of cam) (find-object "Camera")))
    (let ((ray (screen-point-to-ray cam 320 240 640 480)))
      (check-near (ray-direction ray) (vec3 0 0 -1)))
    (multiple-value-bind (x y z) (world-to-screen-point cam (vec3 0 0 0) 640 480)
      (check-near x 320.0) (check-near y 240.0) (check (< 0 z 1)))
    ;; a second camera in the top-left quarter, drawn over the first
    (let ((mini (make-game-object "Mini" :position (vec3 0 10 0))))
      (look-at mini (vec3 0 0 0) (vec3 0 0 -1))
      (add-component mini 'camera :depth 1 :viewport (vec4 0 0 0.5 0.5) :clear-color (vec3 1 1 0)))
    (let ((b (make-recording-backend)))
      (render-scene b)
      (check (= 2 (count :camera (recording-backend-calls b) :key #'first))))
    (let ((b (make-raster-backend 40 40)))
      (render-scene b)
      (check (equal (rgb-at b 2 2) '(255 255 0)) "the mini camera's clear colour, top left")
      (check (equal (rgb-at b 37 37) '(0 0 255)) "the main camera's elsewhere"))))

(defun make-recording-backend () (make-instance 'recording-backend))
