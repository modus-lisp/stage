;;;; routines.lisp -- coroutines, Unity's StartCoroutine, made of parts instead of yields.
;;;;
;;;; A ROUTINE is a recipe: a function of no arguments that makes a fresh STEPPER, a function of the frame's DT that
;;;; returns true when it is done.  The parts below make routines out of routines, so a routine can be started any
;;;; number of times, each run from its own beginning:
;;;;
;;;;   (start-routine door (seq (wait 0.5)
;;;;                            (during 1.0 (lambda (u) (setf (world-position door) (vlerp closed open (ease :out-cubic u)))))
;;;;                            (call (lambda () (play-sound door :creak)))
;;;;                            (wait-until (lambda () (player-gone-p)))
;;;;                            (repeat 3 (seq (call #'blink) (wait 0.2)))))
;;;;
;;;; A routine belongs to its OWNER (a component, an object or the scene): it stops when the owner is destroyed, and
;;;; for a component or object, pauses while it is disabled or inactive.  :UNSCALED runs it on real time, as a pause
;;;; menu's would with TIME-SCALE at 0; :FIXED steps it with the physics.

(in-package #:stage)

(defexport start-routine stop-routine stop-routines routine-running-p
  seq par race wait wait-frames wait-until wait-while call during repeat forever loop-while each-frame
  routine from-stepper)

(defstruct (running (:constructor %make-running (owner stepper when unscaled)))
  owner stepper when unscaled (done nil))

(defun from-stepper (make)
  "A routine from MAKE, a function of no arguments returning a stepper (a function of DT, true when done)."
  make)

(defmacro routine (&body body)
  "A routine whose stepper is BODY, run each frame with DT bound, until it returns true."
  `(lambda () (lambda (dt) (declare (ignorable dt)) ,@body)))

(defun %step (routine) (funcall routine))

(defun wait (seconds)
  "Done after SECONDS of (scaled, or unscaled) time."
  (lambda () (let ((left seconds)) (lambda (dt) (<= (decf left dt) 0)))))

(defun wait-frames (n)
  (lambda () (let ((left n)) (lambda (dt) (declare (ignore dt)) (minusp (decf left))))))

(defun wait-until (predicate)
  (lambda () (lambda (dt) (declare (ignore dt)) (funcall predicate))))

(defun wait-while (predicate)
  (lambda () (lambda (dt) (declare (ignore dt)) (not (funcall predicate)))))

(defun call (fn)
  "Call FN once, at once."
  (lambda () (lambda (dt) (declare (ignore dt)) (funcall fn) t)))

(defun each-frame (fn)
  "FN with DT every frame, forever (or until the routine is stopped)."
  (lambda () (lambda (dt) (funcall fn dt) nil)))

(defun during (seconds fn)
  "FN with the share of SECONDS gone by, 0 first and 1 last, each frame."
  (lambda ()
    (let ((at 0.0) (first t))
      (lambda (dt)
        (if first (setf first nil) (incf at dt))
        (let ((u (if (<= seconds 0) 1.0 (min 1.0 (/ at seconds)))))
          (funcall fn (f u))
          (>= u 1.0))))))

(defun seq (&rest routines)
  "Each of ROUTINES in turn.  A step that finishes lets the next begin in the same frame, so (CALL f)s run at once."
  (lambda ()
    (let ((rest routines) (current nil))
      (lambda (dt)
        (loop
          (unless current
            (when (null rest) (return t))
            (setf current (%step (pop rest))))
          (if (funcall current dt)
              (setf current nil dt 0.0)
              (return nil)))))))

(defun par (&rest routines)
  "All of ROUTINES together; done when every one is."
  (lambda ()
    (let ((steppers (mapcar #'%step routines)))
      (lambda (dt)
        (setf steppers (remove-if (lambda (s) (funcall s dt)) steppers))
        (null steppers)))))

(defun race (&rest routines)
  "All of ROUTINES together; done when the first is."
  (lambda ()
    (let ((steppers (mapcar #'%step routines)))
      (lambda (dt) (some (lambda (s) (funcall s dt)) steppers)))))

(defun repeat (n routine)
  "ROUTINE N times over."
  (lambda ()
    (let ((left n) (current nil))
      (lambda (dt)
        (loop
          (unless current
            (when (<= left 0) (return t))
            (decf left)
            (setf current (%step routine)))
          (if (funcall current dt) (setf current nil dt 0.0) (return nil)))))))

(defun loop-while (predicate routine)
  "ROUTINE again and again while PREDICATE holds at the start of each."
  (lambda ()
    (let ((current nil))
      (lambda (dt)
        (loop
          (unless current
            (unless (funcall predicate) (return t))
            (setf current (%step routine)))
          (if (funcall current dt)
              (progn (setf current nil dt 0.0) (return nil))   ; at most one round a frame: no endless loop
              (return nil)))))))

(defun forever (routine) (loop-while (constantly t) routine))

;;; ---- running them ------------------------------------------------------------------------------------------------

(defun %owner-scene (owner)
  (cond ((typep owner 'scene) owner)
        ((and owner (game-object-of owner)) (or (scene-of (game-object-of owner)) *scene*))
        (t *scene*)))

(defun start-routine (owner routine &key unscaled fixed)
  "Run ROUTINE for OWNER (a component, a game object or a scene) from this frame on; returns a handle for
   STOP-ROUTINE.  Its first step is taken at once, so a routine that begins with CALL acts now."
  (let* ((scene (%owner-scene owner))
         (r (%make-running owner (%step routine) (if fixed :fixed :update) unscaled)))
    (setf (%routines scene) (append (%routines scene) (list r)))
    (when (funcall (running-stepper r) 0.0) (setf (running-done r) t))
    r))

(defun stop-routine (handle) (when handle (setf (running-done handle) t)) nil)

(defun stop-routines (owner)
  "Stop every routine OWNER started."
  (%stop-routines-of owner))

(defun routine-running-p (handle) (and handle (not (running-done handle))))

(defun %stop-routines-of (owner)
  (let ((scene (%owner-scene owner)))
    (when scene
      (dolist (r (%routines scene)) (when (eq (running-owner r) owner) (setf (running-done r) t))))))

(defun %owner-paused-p (owner)
  (typecase owner
    (scene nil)
    (component (not (%live-p owner)))
    (game-object (not (and (scene-of owner) (active-p owner))))
    (t nil)))

(defun %owner-gone-p (owner)
  (typecase owner
    (component (or (%component-destroyed owner) (destroyed-p (game-object-of owner))))
    (game-object (destroyed-p owner))
    (t nil)))

(defun %tick-routines (scene dt when)
  (let ((raw (clock-unscaled-delta (scene-clock scene))))
    (dolist (r (copy-list (%routines scene)))
      (cond ((running-done r))
            ((%owner-gone-p (running-owner r)) (setf (running-done r) t))
            ((not (eq (running-when r) when)))
            ((%owner-paused-p (running-owner r)))
            ((funcall (running-stepper r) (if (and (running-unscaled r) (eq when :update)) raw dt))
             (setf (running-done r) t)))))
  (setf (%routines scene) (remove-if #'running-done (%routines scene))))
