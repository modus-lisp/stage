;;;; demo-test.lisp -- the playground (demo/playground.lisp) played headless: every part of stage at once.

(in-package #:stage-test)

(defun %play (frames script &key touch)
  "The playground, FRAMES frames at 60 a second, SCRIPT feeding input; (values the-scene the-input)."
  (let ((*input* (stage::%make-input)) (scene (stage-demo:make-playground :touch touch)))
    (run-scene scene :platform (make-headless-platform :frames frames :script script))
    (values scene *input*)))

(defun %click (f at) (cond ((= f at) (input-mouse-button :left t)) ((= f (1+ at)) (input-mouse-button :left nil))))

(deftest demo-playground
  (let* ((scene nil) (input nil) (player nil))
    (setf (values scene input) (%play 150 (lambda (f)
                             (when (= f 1)
                               (setf player (find-object-of-type 'stage-demo:player))
                               ;; a ball dropped into the goal from above
                               (instantiate (stage-demo::player-ball player) :position (vec3 7 4.5 -12)))
                             (%click f 2)                      ; hold the pointer
                             (%click f 10)                     ; throw
                             (when (<= 20 f 80) (input-key :w t)) (when (= f 81) (input-key :w nil)))))
    (check (let ((*input* input)) (cursor-locked)) "a click holds the pointer")
    (check (>= stage-demo:*score* 1) "the ball dropped in the goal scores")
    (check (>= (length (find-objects-of-type 'stage-demo:ball scene)) 2) "the dropped ball and a thrown one")
    (check (< (vz (world-position player)) 10.0) "W walks the player forward (-Z)")
    (check-near (vy (world-position player)) 0.9 0.05)
    (let ((lift (find-object "Lift" scene)))
      (check (> (vy (world-position lift)) 1.0) "the lift has risen on its clip"))
    (let ((crates (remove "Crate" (scene-objects scene) :key #'name :test-not #'equal)))
      (check (= 10 (length crates)))
      (check (every (lambda (c) (> (vy (world-position c)) 0.3)) crates) "the crates rest on the ground"))
    (check (plusp (particle-count (get-component (find-object "Fountain" scene) 'particle-system))) "the fountain plays")))

(deftest demo-touch
  (let ((throws 0))
    (%play 40 (lambda (f)
                (setf (car stage::*screen*) 800 (cdr stage::*screen*) 600)
                (case f
                  (2 (input-touch 1 :began 600 300)) (3 (input-touch 1 :ended 602 301))        ; a tap, right: throw
                  (5 (input-touch 2 :began 100 400)) (6 (input-touch 2 :moved 100 320)))     ; the left thumb: walk
                (setf throws (length (find-objects-of-type 'stage-demo:ball))))
          :touch t)
    (check (= 1 throws) "a tap on the right throws")
    (check (< (vz (world-position (find-object-of-type 'stage-demo:player))) 11.5) "the left thumb walks")))

(deftest demo-picture
  (flet ((picture (minimap)
           (let ((*input* (stage::%make-input)) (b (make-raster-backend 96 54)))
             (stage-demo:make-playground :minimap minimap)
             (render-scene b)
             b))
         (region (b x0 y0 x1 y1)
           (loop for y from y0 below y1 sum (loop for x from x0 below x1
                                                  sum (multiple-value-bind (r g bl) (raster-pixel b x y) (+ r g bl))))))
    (let ((with (picture t)) (without (picture nil)))
      ;; the map, top right (0.76..0.98 across, 0.02..0.32 down), is the second camera's, darker than the sky
      (check (< (region with 74 6 75 12) (* 6 150) (region without 74 6 75 12)) "the map's dark border, top right")
      (check (/= (region with 76 2 93 16) (region without 76 2 93 16)) "the map's picture")
      (check (= (region with 0 20 60 54) (region without 0 20 60 54)) "and nowhere else")
      (multiple-value-bind (r g bl) (raster-pixel with 10 2) (check (and (> bl r) (> bl 120)) "sky")))))

(deftest demo-gpu-check
  ;; the scene that shows kiln's GPU next to the rasterizer: each part draws what it says it does
  (let ((*input* (stage::%make-input)) (b (make-raster-backend 103 75)) (colours (make-hash-table :test 'equal)))
    (stage-demo::gpu-check-scene)
    (run-scene *scene* :platform (make-headless-platform :frames 3))
    (render-scene b)
    (check (= 40 (particle-count (get-component (find-object "Burst" *scene*) 'particle-system))) "the burst is out")
    (loop for y from 27 below 48 do (loop for x from 6 below 27
                                          do (setf (gethash (multiple-value-list (raster-pixel b x y)) colours) t)))
    (check (<= (hash-table-count colours) 16) "the nearest texture's squares are flat")
    (multiple-value-bind (r g bl) (raster-pixel b 81 34)
      (check (and (> r 200) (> g 200) (> bl 150)) "additive particles add up to white"))
    (multiple-value-bind (r g bl) (raster-pixel b 74 25)
      (check (and (> r 100) (< g 40) (< bl 40)) "the top right camera clears to its own red"))))

(deftest demo-headset
  ;; the playground in a headset with no hardware: the head turned left, the left stick pushed, the right flicked,
  ;; the trigger pulled
  (let* ((*input* (stage::%make-input)) (scene (stage-demo:make-playground)) (player nil) (yaw0 nil) (pos0 nil)
         (dev (make-simulated-xr-device :width 48 :height 48
                                        :head-rotation (quat-axis-angle (vec3 0 1 0) (/ pi 2)))))
    (setf (sim-xr-script dev)
          (lambda (d f)
            (case f
              (2 (setf player (find-object-of-type 'stage-demo:player)
                       pos0 (world-position player) yaw0 (stage-demo::player-yaw player)))
              (4 (sim-xr-set-hand d :right :trigger 1.0))
              (5 (sim-xr-set-hand d :right :trigger 0.0))
              (8 (sim-xr-set-hand d :right :stick (vec2 0.9 0)))
              (9 (sim-xr-set-hand d :right :stick (vec2 0 0)))
              (10 (sim-xr-set-hand d :left :stick (vec2 0 1)))
              (70 (sim-xr-set-hand d :left :stick (vec2 0 0))))))
    (let ((*xr* dev)) (run-scene scene :platform (make-headless-platform :frames 80)))
    (check (= 1 (length (find-objects-of-type 'stage-demo:ball scene))) "the trigger threw a ball")
    (check (equal (mapcar #'first (sim-xr-haptics dev)) '(:right)) "and buzzed the right hand")
    (check-near (- (stage-demo::player-yaw player) yaw0) (- (rad 30)) 1e-4)
    ;; the head looked left (-X) and the body turned 30 degrees right of that: walked toward -X, a little -Z
    (let ((d (v- (world-position player) pos0)))
      (check (< (vx d) -3.0) "the left stick walks where the head looks")
      (check (< (vz d) -1.0) "... turned by the flick"))
    (let ((b (sim-xr-backend dev 0)))
      (check (plusp (length (remove 0 (raster-pixels b)))) "the left eye drawn"))))

(deftest demo-headset-hands
  ;; the playground's balls in a headset, once they have come to rest: the right grip takes one from 2.5 m off, the
  ;; left hand's pointer makes another hop
  (let* ((*input* (stage::%make-input)) (scene (stage-demo:make-playground))
         (player (let ((*scene* scene)) (find-object-of-type 'stage-demo:player)))
         (dev (make-simulated-xr-device :width 16 :height 16)) (far nil) (other nil) (seen '()))
    (setf (world-position player) (vec3 0 1.0 6.5))
    (flet ((aim (d hand at)
             (let* ((rig (game-object-of (let ((*scene* scene)) (find-object-of-type 'xr-rig))))
                    (local (vec3 (if (eq hand :left) -0.2 0.2) 1.1 -0.3))
                    (from (v+ (world-position rig) local)))
               (sim-xr-set-hand d hand :position local :rotation (quat-look-rotation (v- (world-position at) from))))))
      (setf (sim-xr-script dev)
            (lambda (d f)
              (when (= f 200)
                (let* ((*scene* scene)
                       (balls (sort (mapcar #'game-object-of (find-objects-of-type 'stage-demo::hop))
                                    #'< :key (lambda (b) (vx (world-position b))))))
                  (setf other (second balls) far (third balls))))          ; at x -2 and x 0, 2.5 m ahead
              (when (<= 200 f 201) (aim d :right far))
              (when (<= 200 f 205) (aim d :left other))                      ; it may still be rolling: kept in sight
              (case f
                (201 (sim-xr-set-hand d :right :squeeze 1.0))
                (202 (sim-xr-set-hand d :left :trigger 1.0))
                (204 (sim-xr-set-hand d :left :trigger 0.0))))))
    (let ((*xr* dev))
      (run-scene scene :platform (make-headless-platform :frames 210)
                       :on-frame (lambda (s) (declare (ignore s))
                                   (when other
                                     (push (list (xr-held :right) (vy (rigidbody-velocity (get-component other 'rigidbody)))
                                                 (frame-count))
                                           seen)))))
    (setf seen (reverse seen))
    (check (and far (eq (first (car (last seen))) (get-component far 'xr-grabbable))) "the grip took the far ball")
    (check (< (vlength (v- (world-position far) (xr-hand-position :right))) 0.05) "... into the hand")
    (check (some (lambda (e) (> (second e) 3.0)) (nthcdr 4 seen)) "the pointer's click made the other hop")
    (check (member :left (mapcar #'first (sim-xr-haptics dev))) "and buzzed the left hand")))

(defparameter *stage-root*
  (merge-pathnames "../" (make-pathname :name nil :type nil :defaults #.(or *compile-file-truename* *load-truename*))))

(deftest demo-android-loads-every-file
  ;; demo/android.lisp loads stage's sources itself (no ASDF on the phone): the same files as stage.asd's, in its order
  (let* ((asd (with-open-file (in (merge-pathnames "stage.asd" *stage-root*))
                (let* ((*package* (find-package '#:stage-test)) (form (read in))     ; (defsystem "stage" ...)
                       (src (find "src" (getf (cddr form) :components) :key #'second :test #'equal)))
                  (mapcar #'second (getf (cddr src) :components)))))
         (text (with-open-file (in (merge-pathnames "demo/android.lisp" *stage-root*))
                 (let ((s (make-string (file-length in)))) (subseq s 0 (read-sequence s in)))))
         (listed (loop with at = 0 and key = "\"stage/src/"
                       for i = (search key text :start2 at) while i
                       collect (let ((e (position #\" text :start (+ i (length key)))))
                                 (prog1 (subseq text (+ i (length key)) e) (setf at e))))))
    (check (> (length asd) 15) "stage.asd's files read")
    (check (equal listed (remove "cli" asd :test #'string=)) "android.lisp loads stage.asd's files, in order")))
