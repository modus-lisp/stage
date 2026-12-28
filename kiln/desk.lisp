;;;; desk.lisp -- stage on the bare desk (a PC's, no system under it): a scene has the whole screen, its keyboard and
;;;; pointer, until QUIT-SCENE or F12.  After vessel's pc-kepler-gpu.lisp, sound.lisp and pc-game.lisp.
;;;;
;;;;   (stage-kiln:run-on-desk 'make-my-scene)

(in-package #:stage-kiln)

(export '(run-on-desk desk-platform))

(defclass desk-platform (kiln-platform)
  ((view :initarg :view :reader desk-view)))

(defmethod platform-poll ((p desk-platform))
  (loop for e = (cl-user::%t4-game-event) until (zerop e) do (decode-event e))
  (when (key-down :f12) (quit-scene))
  t)

(defmethod platform-wait ((p desk-platform)) nil)      ; a picture waits for the one before it to be on the screen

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
             (run-scene (funcall make) :on-frame on-frame)))
      (cl-user::%t4-game-keys nil)
      (kiln-gpu:gpu-view-remove view))))
