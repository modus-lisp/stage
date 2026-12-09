;;;; app.lisp -- the loop: a platform's events in, a frame of the scene, a picture out, again.
;;;;
;;;;   (run-scene scene)                                  on *PLATFORM* (kiln's, once kiln/kiln.lisp is loaded)
;;;;   (run-scene scene :platform (make-headless-platform :frames 120))   no window: a fixed step, N frames, for tests
;;;;                                                      and pictures (its backend can be the rasterizer)
;;;;
;;;; A PLATFORM is what a machine gives a game: its events, its frame clock, a render backend and an audio backend.
;;;;
;;;;   (platform-start p scene)      once: a window, the backends made current
;;;;   (platform-poll p)             this frame's events into *INPUT*; NIL when the window has closed
;;;;   (platform-delta p)            seconds since the last frame
;;;;   (platform-render p scene)     the frame drawn
;;;;   (platform-wait p)             until it is time for the next one (the screen's refresh)
;;;;   (platform-stop p)

(in-package #:stage)

(defexport platform *platform* *tenure-heap* platform-start platform-poll platform-delta platform-render platform-wait
  platform-stop platform-backend run-scene quit-scene *quit*
  headless-platform make-headless-platform headless-platform-frame *on-frame*)

(defclass platform ()
  ((backend :initarg :backend :initform nil :accessor platform-backend)))

(defgeneric platform-start (platform scene) (:method ((p platform) scene) (declare (ignore scene)) nil))
(defgeneric platform-poll (platform) (:method ((p platform)) t))
(defgeneric platform-delta (platform))
(defgeneric platform-render (platform scene)
  (:method ((p platform) scene) (when (platform-backend p) (render-scene (platform-backend p) scene))))
(defgeneric platform-wait (platform) (:method ((p platform)) nil))
(defgeneric platform-stop (platform) (:method ((p platform)) nil))

(defvar *platform* nil "The machine's platform, which RUN-SCENE runs on unless told another.")
(defvar *quit* nil "Set (by QUIT-SCENE) to end RUN-SCENE after this frame.")
(defvar *on-frame* nil "A function of (scene) called after each frame is drawn, or NIL.")

(defun quit-scene () (setf *quit* t))

(defvar *tenure-heap* t
  "On Modus, the first RUN-SCENE on a real platform (not headless) makes the heap as it is then -- the code, the
   assets, the scene -- an old space its collector no longer copies (GC-TENURE): a collection then pauses ~2 ms on
   the Pi 5, not ~25, which a headset shows as a dropped frame or four.  NIL leaves the heap alone; an image
   saved later (SAVE-IMAGE refuses a tenured heap) should be built headless or with this NIL.")

(defvar *tenured* nil "Whether %TENURE-HEAP has run in this process.")

(defun %tenure-heap (platform)
  (when (and *tenure-heap* (not *tenured*) (not (typep platform 'headless-platform)))
    (setf *tenured* t)
    #+modus
    (let ((f (loop for p in (list-all-packages)
                   thereis (let ((x (find-symbol "GC-TENURE" p))) (and x (fboundp x) x)))))
      (when f (handler-case (funcall f) (error () nil))))))

(defun run-scene (&optional (scene *scene*) &key (platform *platform*) on-frame)
  "Run SCENE until the window closes or QUIT-SCENE: each frame the events, a step of the scene, a picture.  Returns
   the scene."
  (unless platform (error "stage: no platform -- load kiln/kiln.lisp, or pass :PLATFORM (make-headless-platform)"))
  (let ((*scene* scene) (*quit* nil))
    (platform-start platform scene)
    (%tenure-heap platform)
    (unwind-protect
         (loop
           (input-new-frame)
           ;; a headset sets the pace: its frame waited for first, its poses read for this step
           (let ((xr (and *xr* (%xr-begin-frame))))
             (when (eq xr :exit) (stop-xr))
             (unless (platform-poll platform) (return))
             (when xr (%xr-feed-input))
             (scene-step scene (platform-delta platform))
             (case xr
               (:draw (%xr-render scene))
               (:skip (xr-device-frame-end *xr*))
               (t (platform-render platform scene)))
             (when on-frame (funcall on-frame scene))
             (when *on-frame* (funcall *on-frame* scene))
             (when *quit* (return))
             (unless (member xr '(:draw :skip)) (platform-wait platform))))
      (platform-stop platform)
      (stop-xr))
    scene))

;;; ---- headless: no window, a fixed step -------------------------------------------------------------------------

(defclass headless-platform (platform)
  ((frames :initarg :frames :initform nil :documentation "Stop after this many frames (NIL: when told to).")
   (dt :initarg :dt :initform (/ 1.0 60))
   (frame :initform 0 :accessor headless-platform-frame)
   (script :initarg :script :initform nil
           :documentation "A function of (frame-number) called before each frame's step: feed it input here.")))

(defun make-headless-platform (&key frames (dt (/ 1.0 60)) backend script)
  "A platform with no window: each frame DT long, FRAMES of them, drawn into BACKEND if given (a raster backend makes
   pictures).  SCRIPT, called with the frame number before each step, can feed input."
  (make-instance 'headless-platform :frames frames :dt dt :backend backend :script script))

(defmethod platform-poll ((p headless-platform))
  (with-slots (frames frame script) p
    (when (and frames (>= frame frames)) (return-from platform-poll nil))
    (when script (funcall script frame))
    (incf frame)
    t))

(defmethod platform-delta ((p headless-platform)) (slot-value p 'dt))
