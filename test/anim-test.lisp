(in-package #:stage-test)

(deftest easing
  (dolist (k '(:linear :in-quad :out-quad :in-out-quad :in-cubic :out-cubic :in-out-cubic :in-quart :out-quint
               :in-sine :out-sine :in-out-sine :in-expo :out-expo :in-out-expo :in-circ :out-circ :in-back :out-back
               :in-out-back :in-elastic :out-elastic :in-out-elastic :in-bounce :out-bounce :in-out-bounce))
    (check-near (ease k 0) 0.0)
    (check-near (ease k 1) 1.0))
  (check-near (ease :in-quad 0.5) 0.25)
  (check-near (ease :out-quad 0.5) 0.75)
  (check-near (ease :in-out-cubic 0.5) 0.5)
  (check (< (ease :in-back 0.2) 0) "back overshoots below 0")
  (check-near (ease (lambda (u) (* u u u)) 0.5) 0.125))

(deftest tweens
  (let ((*scene* (make-scene "t")) (done 0) (seen '()))
    (let* ((go (make-game-object "T"))
           (h (tween-position go (vec3 10 0 0) 0.5 :ease :out-cubic :on-complete (lambda () (incf done)))))
      (dotimes (i 20) (scene-step *scene* 0.05))
      (check-near (world-position go) (vec3 10 0 0))
      (check (= done 1))
      (check (not (routine-running-p h))))
    ;; numbers, a delay, two loops ping-ponged: ends back at the start
    (let ((go (make-game-object)) (v nil))
      (tween go 0.2 (lambda (x) (setf v x) (push x seen)) 0 1 :delay 0.1 :loops 2 :ping-pong t)
      (scene-step *scene* 0.05)
      (check (null v) "still in its delay")
      (dotimes (i 20) (scene-step *scene* 0.05))
      (check-near v 0.0)
      (check (some (lambda (x) (> x 0.99)) seen) "reached the far end"))
    ;; rotation, slerped
    (let ((go (make-game-object)) (q (quat-axis-angle (vec3 0 1 0) 2.0)))
      (tween-rotation go q 0.3)
      (dotimes (i 10) (scene-step *scene* 0.05))
      (check (< (quat-angle (world-rotation go) q) 1e-3)))
    ;; scale from a number, colour of a material
    (let ((go (make-game-object)) (m (make-material :color '(1 0 0))))
      (tween-scale go 3 0.2)
      (tween-color m '(0 0 1 1) 0.2)
      (dotimes (i 10) (scene-step *scene* 0.05))
      (check-near (local-scale go) (vec3 3 3 3))
      (check-near (material-color m) (vec4 0 0 1 1)))))

(deftest curves
  ;; Hermite: 0 -> 1 over one second with zero tangents is smoothstep
  (let ((c (make-curve (list (list 0 0 0 0) (list 1 1 0 0)))))
    (check-near (curve-evaluate c 0.5) 0.5)
    (check-near (curve-evaluate c 0.25) (+ (* 3 0.0625) (* -2 0.015625)))
    (check-near (curve-evaluate c 2.0) 1.0 1e-5))
  ;; tangents 1 make the line y = x
  (let ((c (make-curve (list (list 0 0 1 1) (list 2 2 1 1)))))
    (check-near (curve-evaluate c 0.7) 0.7))
  ;; smooth tangents through three keys: symmetric peak
  (let ((c (make-curve '((0 0) (1 2) (2 0)))))
    (check-near (curve-evaluate c 1) 2.0)
    (check-near (curve-evaluate c 0.5) (curve-evaluate c 1.5)))
  (let ((c (make-curve '((0 0) (1 10)) :interpolation :linear :wrap :loop)))
    (check-near (curve-evaluate c 0.3) 3.0)
    (check-near (curve-evaluate c 1.3) 3.0)
    (setf (curve-wrap c) :ping-pong)
    (check-near (curve-evaluate c 1.3) 7.0)
    (setf (curve-wrap c) :clamp)
    (check-near (curve-evaluate c -1) 0.0))
  (let ((c (make-curve '((0 0) (1 10)) :interpolation :step)))
    (check-near (curve-evaluate c 0.9) 0.0))
  ;; vectors and quaternions
  (let ((c (make-curve (list (list 0 (vec3 0 0 0)) (list 1 (vec3 2 4 6))) :interpolation :linear)))
    (check-near (curve-evaluate c 0.5) (vec3 1 2 3)))
  (let* ((q (quat-axis-angle (vec3 0 1 0) 1.0))
         (c (make-curve (list (list 0 (quat-identity)) (list 1 q)) :interpolation :linear :kind :quaternion)))
    (check-near (quat-angle (quat-identity) (curve-evaluate c 0.5)) 0.5)))

(deftest clips
  (let ((*scene* (make-scene "t")) (fired 0))
    (let* ((root (make-game-object "Robot"))
           (arm (make-game-object "Arm" :parent root))
           (hand (make-game-object "Hand" :parent arm))
           (up (make-clip "up" (list (make-track "Arm/Hand" :position
                                                 (make-curve (list (list 0 (vec3 0 0 0)) (list 1 (vec3 0 2 0)))
                                                             :interpolation :linear)))
                          :events (list (cons 0.5 (lambda (a) (declare (ignore a)) (incf fired))))))
           (side (make-clip "side" (list (make-track "Arm/Hand" :position
                                                     (make-curve (list (list 0 (vec3 4 0 0)) (list 1 (vec3 4 0 0)))
                                                                 :interpolation :linear)))
                            :wrap :loop))
           (anim (add-component root 'animation :clips (list up side))))
      (scene-step *scene* 0.0)          ; START: the first clip plays by itself
      (dotimes (i 5) (scene-step *scene* 0.1))
      (check-near (local-position hand) (vec3 0 1 0))
      (check (animation-playing-p anim "up"))
      (dotimes (i 8) (scene-step *scene* 0.1))
      (check-near (local-position hand) (vec3 0 2 0))
      (check (= fired 1) "the event fired once")
      (check (not (animation-playing-p anim)) "a :once clip ends")
      ;; a crossfade: halfway through, halfway between
      (setf (clip-wrap up) :clamp)
      (play-animation anim "up" :from 1.0)
      (scene-step *scene* 0.0)
      (crossfade-animation anim "side" 0.4)
      (scene-step *scene* 0.1)
      (scene-step *scene* 0.1)
      (check-near (local-position hand) (vec3 2 1 0) 0.05)
      (dotimes (i 5) (scene-step *scene* 0.1))
      (check-near (local-position hand) (vec3 4 0 0))
      (check (animation-playing-p anim "side"))
      (check (not (animation-playing-p anim "up")))
      (stop-animation anim)
      (check (not (animation-playing-p anim))))))
