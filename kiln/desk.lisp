;;;; desk.lisp -- stage on the bare desk (a PC's, no system under it): a scene has the whole screen, its keyboard and
;;;; pointer, until QUIT-SCENE or its user leaves: Esc (while the scene holds the pointer, the first one lets that go),
;;;; a click on the sign at the top left that says so, or F12.  After vessel's pc-kepler-gpu.lisp, sound.lisp and
;;;; pc-game.lisp.
;;;;
;;;;   (stage-kiln:run-on-desk 'make-my-scene)

(in-package #:stage-kiln)

(export '(run-on-desk desk-platform))

(defclass desk-platform (kiln-platform)
  ((view :initarg :view :reader desk-view)))

(defmethod platform-poll ((p desk-platform))
  (loop for e = (cl-user::%t4-game-event) until (zerop e) do (decode-event e))
  (cond ((key-down :f12) (quit-scene))
        ((cursor-locked) (when (key-down :escape) (setf (cursor-locked) nil)))
        ((or (key-down :escape) (and (mouse-button-down :left) (%on-exit-sign-p (mouse-position)))) (quit-scene)))
  t)

(defmethod platform-wait ((p desk-platform)) nil)      ; a picture waits for the one before it to be on the screen

;;; ---- the way out, always on the screen --------------------------------------------------------------------------

(defparameter *exit-sign* (vec4 0.01 0.015 0.15 0.045) "Where the sign is: x y width height, 0..1 of the screen.")

(defcomponent exit-sign () ()
  (:documentation "What Esc does now, on its object's TEXT-PANEL."))

(defmethod late-update ((s exit-sign))
  (let ((p (get-component s 'text-panel)) (text (if (cursor-locked) "Esc: free the pointer" "Close (Esc)")))
    (unless (string= text (text-panel-text p)) (setf (text-panel-text p) text))))

(defun %on-exit-sign-p (at)
  (let ((x (/ (vx at) (max 1 (screen-width)))) (y (/ (vy at) (max 1 (screen-height)))) (r *exit-sign*))
    (and (<= (vx r) x (+ (vx r) (vz r))) (<= (vy r) y (+ (vy r) (vw r))))))

(defun add-exit-sign (scene)
  "The sign and a camera of its own that sees nothing else, a kilometre under SCENE, drawn over its picture."
  (let* ((*scene* scene) (aspect (/ (* (vz *exit-sign*) 16) (* (vw *exit-sign*) 10)))   ; about a screen's
         (sign (make-game-object "Exit sign" :position (vec3 0 -1000 0)))
         (eye (make-game-object "Exit sign's camera" :position (vec3 0 -1000 1))))
    (add-component sign 'text-panel :text "Close (Esc)" :size 0.55 :width (* 2.2 aspect) :height 1.1 :padding 0.2 :align :center)
    (add-component sign 'exit-sign)
    (add-component eye 'camera :orthographic t :ortho-size 0.5 :near 0.5 :far 2.0 :depth 1000 :viewport *exit-sign*
                               :clear :depth)
    scene))

(defun run-on-desk (make &key on-frame)
  "The scene that MAKE, a function, answers, on the whole screen; then the desk again."
  (let* ((view (kiln-gpu:gpu-view 0 0 0 0)) (*cursor-lock-hook* 'cl-user::%t4-game-hold) (*audio-backend* *audio-backend*) (*tenure-heap* nil)
         (*input* (stage::%make-input)))                ; no key or pointer held since the scene before
    (reset-axes)
    (unwind-protect
         (progn
           (cl-user::%t4-game-keys t)
           (when (kiln-sound:sound-open) (setf *audio-backend* (make-instance 'kiln-audio)))
           (let ((*platform* (make-instance 'desk-platform :view view :backend (make-kiln-backend :view view))))
             (run-scene (add-exit-sign (funcall make)) :on-frame on-frame)))
      (cl-user::%t4-game-keys nil)
      (kiln-gpu:gpu-view-remove view))))
