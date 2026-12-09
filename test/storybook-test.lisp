;;;; storybook-test.lisp -- demo/storybook.lisp played headless: every station built, every button pressed, the ways
;;;; of getting about (keys, a click, E, a tap, a headset's pointer) tried.

(in-package #:stage-test)

(defun %storybook (&key touch) (let ((*input* (stage::%make-input))) (stage-demo:make-storybook :touch touch)))

(defun %buttons (scene) (find-objects-of-type 'stage-demo:button scene))

(deftest storybook-stations
  (let* ((*input* (stage::%make-input)) (scene (stage-demo:make-storybook)) (*scene* scene))
    (check (= 16 (length (stage-demo:storybook-station-names))))
    (check (= 16 (length stage-demo::*station-objects*)))
    (check (every (lambda (o) (find-child o "Sign")) stage-demo::*station-objects*) "each station has its sign")
    (run-scene scene :platform (make-headless-platform :frames 20))
    (check (every (lambda (p) (text-panel-quad p)) (find-objects-of-type 'text-panel scene))
           "every text panel has drawn (the inactive window stats aside)")
    (check (find-object "Bouncer" scene) "the glTF triangle is in")
    ;; every button, pressed: nothing signals, and the scene runs on
    (let ((errors 0))
      (dolist (b (%buttons scene))
        (handler-case (stage-demo::press b) (error (e) (incf errors) (format t "~&  ~A: ~A~%" (name b) e))))
      (check (zerop errors) "every button presses cleanly")
      (run-scene scene :platform (make-headless-platform :frames 30))
      (check (find-object "Map camera" scene) "the Map button made the map camera")
      (check (> (particle-count (get-component (find-object "Sparks" scene) 'particle-system)) 20) "sparks burst")
      (check (find-object "Block" scene) "Spawn made blocks"))
    ;; standing before each station: it is ahead, a few metres off
    (let ((v (get-component (find-object "Visitor" scene) 'stage-demo:visitor)))
      (dotimes (i 16)
        (stage-demo:go-to-station i v)
        (let* ((st (nth i stage-demo::*station-objects*))
               (to (v- (world-position st) (world-position v))))
          (check (< 1.5 (vlength (vec3 (vx to) 0 (vz to))) 3.5))
          (check (> (vdot (vnormalize (vec3 (vx to) 0 (vz to))) (forward v)) 0.99) "facing it"))))
    ;; render one: the signs' textures are what it shows
    (let ((b (make-raster-backend 64 36)))
      (render-scene b)
      (check (plusp (getf (render-stats) :drawn))))))

(deftest storybook-getting-about
  (let* ((*input* (stage::%make-input)) (scene (stage-demo:make-storybook)) (v nil))
    (run-scene scene :platform (make-headless-platform
                                :frames 40
                                :script (lambda (f)
                                          (case f
                                            (1 (setf v (get-component (find-object "Visitor") 'stage-demo:visitor)))
                                            (3 (input-key :3 t)) (4 (input-key :3 nil))
                                            (8 (input-key :tab t)) (9 (input-key :tab nil))))))
    (check (= 3 (stage-demo::visitor-station v)) "3 then Tab: the fourth station")
    (let ((*scene* scene))
      ;; E presses the button ahead: aimed at the physics station's Drop
      (let* ((drop (find-if (lambda (b) (search "Drop" (name b))) (%buttons scene)))
             (eye (stage-demo::visitor-eye v)) (balls0 (count "Sphere" (scene-objects scene) :key #'name :test #'equal))
             (yaw nil) (pitch nil))
        (let* ((d (v- (world-position drop) (world-position eye))))
          (setf yaw (atan (- (vx d)) (- (vz d))) pitch (atan (vy d) (vlength (vec3 (vx d) 0 (vz d))))))
        (run-scene scene :platform (make-headless-platform
                                    :frames 6
                                    :script (lambda (f)
                                              (setf (stage-demo::visitor-yaw v) yaw (stage-demo::visitor-pitch v) pitch)
                                              (case f (2 (input-key :e t)) (3 (input-key :e nil))))))
        (check (= (+ balls0 3) (count "Sphere" (scene-objects scene) :key #'name :test #'equal)) "E pressed Drop")))
    ;; H: home
    (run-scene scene :platform (make-headless-platform :frames 4 :script (lambda (f) (case f (1 (input-key :h t)) (2 (input-key :h nil))))))
    (check (= -1 (stage-demo::visitor-station v)) "H, the hub")))

(deftest storybook-click-and-tap
  ;; the pointer free: a click on a hub button hops; on glass, a tap does, and the top right corner hops on
  (flet ((hub-button-pixel (scene i w h)
           (let* ((*scene* scene)
                  (b (find-if (lambda (b) (and (equal (name b) (format nil "Button ~A" (stage-demo::%key-name (nth i stage-demo::*station-keys*))))
                                               (> (vz (world-position b)) 0)))
                              (%buttons scene)))
                  (cam (get-component (find-object "Eye") 'camera)))
             (multiple-value-bind (x y) (world-to-screen-point cam (world-position b) w h) (values (round x) (round y))))))
    (let* ((*input* (stage::%make-input)) (scene (stage-demo:make-storybook)) (x 0) (y 0))
      (setf (car stage::*screen*) 800 (cdr stage::*screen*) 600)
      (run-scene scene :platform (make-headless-platform :frames 2))
      (setf (values x y) (hub-button-pixel scene 4 800 600))
      (run-scene scene :platform (make-headless-platform
                                  :frames 4 :script (lambda (f) (setf (car stage::*screen*) 800 (cdr stage::*screen*) 600)
                                                      (case f (1 (input-mouse-move x y)) (2 (input-mouse-button :left t))
                                                        (3 (input-mouse-button :left nil))))))
      (check (= 4 (stage-demo::visitor-station (get-component (find-object "Visitor" scene) 'stage-demo:visitor)))
             "a click on hub button 5")
      (check (not (let ((*input* *input*)) (cursor-locked))) "and the pointer stays free"))
    (let* ((*input* (stage::%make-input)) (scene (stage-demo:make-storybook :touch t)) (x 0) (y 0))
      (setf (car stage::*screen*) 800 (cdr stage::*screen*) 600)
      (run-scene scene :platform (make-headless-platform :frames 2))
      (setf (values x y) (hub-button-pixel scene 1 800 600))
      (run-scene scene :platform (make-headless-platform
                                  :frames 8 :script (lambda (f) (setf (car stage::*screen*) 800 (cdr stage::*screen*) 600)
                                                      (case f (1 (input-touch 1 :began x y)) (2 (input-touch 1 :ended x y))
                                                        (4 (input-touch 2 :began 780 20)) (5 (input-touch 2 :ended 780 20))))))
      (check (= 2 (stage-demo::visitor-station (get-component (find-object "Visitor" scene) 'stage-demo:visitor)))
             "a tap on hub button 2, then the top right corner: station 3"))))

(deftest storybook-headset
  ;; in a headset: the right hand points at hub button 7 and pulls; the visitor is taken there, and the wrist shows
  ;; the numbers
  (let* ((*input* (stage::%make-input)) (scene (stage-demo:make-storybook))
         (dev (make-simulated-xr-device :width 16 :height 16)) (target nil))
    (setf (sim-xr-script dev)
          (lambda (d f)
            (when (and (<= 2 f 6) (null target))
              (let ((*scene* scene))
                (setf target (find-if (lambda (b) (and (equal (name b) "Button 7") (> (vz (world-position b)) 0)))
                                      (%buttons scene)))))
            (when (<= 2 f 6)
              (let* ((*scene* scene) (rig (find-object-of-type 'xr-rig))
                     (local (vec3 0.2 1.1 -0.3))
                     (from (transform-point (game-object-of rig) local)))
                (sim-xr-set-hand d :right :position local
                                          :rotation (quat* (quat-inverse (world-rotation (game-object-of rig)))
                                                           (quat-look-rotation (v- (world-position target) from))))))
            (case f (4 (sim-xr-set-hand d :right :trigger 1.0)) (5 (sim-xr-set-hand d :right :trigger 0.0)))))
    (let ((*xr* dev)) (run-scene scene :platform (make-headless-platform :frames 30)))
    (let* ((*scene* scene) (v (get-component (find-object "Visitor") 'stage-demo:visitor)))
      (check (= 6 (stage-demo::visitor-station v)) "the pointer pressed hub button 7")
      (check (member :right (mapcar #'first (sim-xr-haptics dev))) "and buzzed the right hand")
      (check (search "fps" (text-panel-text (get-component (find-object "Wrist stats") 'text-panel))) "wrist numbers"))))
