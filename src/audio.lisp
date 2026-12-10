;;;; audio.lisp -- sounds placed in the scene: clips, sources and the listener, through an audio backend.
;;;;
;;;;   (defvar *hum* (tone-clip 220 :seconds 1))
;;;;   (add-component cube 'audio-source :clip *hum* :loop t :play-on-awake t :spatial t)
;;;;   (add-component camera 'audio-listener)
;;;;   (play-one-shot (get-component door 'audio-source) *creak*)
;;;;
;;;; A CLIP is mono samples (single-floats, -1..1) at a rate.  A spatial source is heard from the listener: quieter
;;;; with distance (Unity's logarithmic roll-off between MIN-DISTANCE and MAX-DISTANCE) and panned by where it is to
;;;; the listener's right or left, worked out here each frame, so any backend that can play a voice at a gain and a
;;;; pan can place sounds.  NULL-AUDIO, the default, plays nothing and keeps what it was asked; kiln's (kiln/kiln.lisp)
;;;; is kiln-sound.

(in-package #:stage)

(defexport audio-clip make-audio-clip audio-clip-samples audio-clip-rate audio-clip-length audio-clip-name tone-clip
  pluck-clip noise-clip
  audio-source audio-source-clip audio-source-volume audio-source-pitch audio-source-loop audio-source-play-on-awake
  audio-source-spatial audio-source-min-distance audio-source-max-distance audio-source-mute
  play-source stop-source pause-source source-playing-p play-one-shot play-clip-at-point
  audio-listener *audio-backend* *master-volume*
  audio-backend null-audio null-audio-log audio-play audio-voice-set audio-stop audio-playing-p audio-pump
  spatial-gain-pan)

(defclass audio-clip ()
  ((name :initarg :name :initform nil :accessor audio-clip-name)
   (samples :initarg :samples :accessor audio-clip-samples :documentation "Mono single-floats, -1..1.")
   (rate :initarg :rate :initform 48000 :accessor audio-clip-rate)))

(defun make-audio-clip (samples &key (rate 48000) name)
  (make-instance 'audio-clip :samples (coerce samples '(simple-array single-float (*))) :rate rate :name name))

(defun audio-clip-length (clip) (/ (length (audio-clip-samples clip)) (float (audio-clip-rate clip))))

(defmethod copy-field ((c audio-clip)) c)

(defun %clip-from (seconds rate fn name)
  (let* ((n (round (* seconds rate))) (s (make-array n :element-type 'single-float)))
    (dotimes (i n) (setf (aref s i) (f (funcall fn i n))))
    (make-audio-clip s :rate rate :name name)))

(defun tone-clip (frequency &key (seconds 1) (rate 48000) (timbre '(0.6 0.25 0.1)))
  "A steady tone with harmonics TIMBRE: whole cycles when FREQUENCY * SECONDS is whole, so it loops cleanly."
  (let ((w (/ (* 2 pi frequency) rate)))
    (%clip-from seconds rate (lambda (i n) (declare (ignore n)) (loop for a in timbre for k from 1 sum (* a (sin (* k w i)))))
                (format nil "tone ~A" frequency))))

(defun pluck-clip (frequency &key (seconds 0.25) (rate 48000))
  "A note that starts bright and dies away."
  (let ((w (/ (* 2 pi frequency) rate)))
    (%clip-from seconds rate (lambda (i n) (* (exp (/ (* -6.0 i) n)) (+ (* 0.7 (sin (* w i))) (* 0.3 (sin (* 2 w i))))))
                (format nil "pluck ~A" frequency))))

(defun noise-clip (&key (seconds 0.3) (rate 48000) (decay 8.0))
  "A burst of noise that dies away: a hit, a crash."
  (let ((state (make-random-state t)))
    (%clip-from seconds rate (lambda (i n) (* (exp (/ (* (- decay) i) n)) (- (random 2.0 state) 1.0))) "noise")))

;;; ---- the backend -------------------------------------------------------------------------------------------------

(defclass audio-backend () ())
(defgeneric audio-play (backend clip &key gain pan loop) (:documentation "A voice: CLIP playing from its start."))
(defgeneric audio-voice-set (backend voice &key gain pan) (:documentation "A playing voice's new gain and pan."))
(defgeneric audio-stop (backend voice))
(defgeneric audio-playing-p (backend voice))
(defgeneric audio-pump (backend) (:documentation "Once a frame: keep the speaker fed.") (:method ((b audio-backend)) nil))

(defclass null-audio (audio-backend)
  ((log :initform '() :accessor null-audio-log)
   (voices :initform (make-hash-table :test 'eq) :accessor %na-voices)))

(defstruct (null-voice (:constructor %null-voice (clip loop gain pan started))) clip loop gain pan started)

(defmethod audio-play ((b null-audio) clip &key (gain 1.0) (pan 0.0) loop)
  (let ((v (%null-voice clip loop gain pan (get-internal-real-time))))
    (push (list :play (audio-clip-name clip) gain pan loop) (null-audio-log b))
    (setf (gethash v (%na-voices b)) t)
    v))
(defmethod audio-voice-set ((b null-audio) voice &key (gain 1.0) (pan 0.0))
  (setf (null-voice-gain voice) gain (null-voice-pan voice) pan))
(defmethod audio-stop ((b null-audio) voice) (remhash voice (%na-voices b)))
(defmethod audio-playing-p ((b null-audio) voice)
  (and (gethash voice (%na-voices b))
       (or (null-voice-loop voice)
           (< (/ (- (get-internal-real-time) (null-voice-started voice)) internal-time-units-per-second)
              (audio-clip-length (null-voice-clip voice))))))

(defvar *audio-backend* (make-instance 'null-audio))
(defvar *master-volume* 1.0)

;;; ---- the listener and the sources --------------------------------------------------------------------------------

(defcomponent audio-listener () ()
  (:documentation "Where the scene is heard from (the camera, usually): one a scene."))

(defcomponent audio-source ()
  ((clip nil)
   (volume 1.0)
   (pitch 1.0 :documentation "Kept for scripts; the backends here play at the clip's own pitch.")
   (loop nil)
   (play-on-awake nil)
   (mute nil)
   (spatial nil :documentation "Heard from where it is (T), or the same everywhere (NIL).")
   (min-distance 1.0 :documentation "Full volume within this.")
   (max-distance 50.0 :documentation "No quieter past this.")
   (voice nil :transient t)
   (one-shots '() :transient t)))

(defmethod on-enable ((s audio-source))
  (when (and (audio-source-play-on-awake s) (audio-source-clip s) (not (audio-source-voice s))) (play-source s)))
(defmethod on-disable ((s audio-source)) (stop-source s))
(defmethod on-destroy ((s audio-source)) (stop-source s))

(defun spatial-gain-pan (listener-position listener-right source-position &key (min-distance 1.0) (max-distance 50.0))
  "(values gain pan) of a sound at SOURCE-POSITION heard at LISTENER-POSITION, whose right is LISTENER-RIGHT."
  (let* ((d (v- source-position listener-position)) (dist (vlength d))
         (gain (/ min-distance (max min-distance (min dist max-distance))))
         (pan (if (< dist 1e-4) 0.0 (* 0.9 (vdot (v/ d dist) listener-right)))))
    (values (f gain) (f pan))))

(defun %listener ()
  ;; through the scene's index by type, not a walk of every object: it is asked for each spatial sound, each frame
  ;; (on a Quest the walk was 1.2 ms of a frame)
  (if *scene*
      (find-if #'%live-p (%all-of-type 'audio-listener *scene*))
      (let ((l (find-object-of-type 'audio-listener))) (and l (%live-p l) l))))

(defun %source-gain-pan (s &optional (volume (audio-source-volume s)))
  (let ((v (* volume *master-volume* (if (audio-source-mute s) 0 1))) (l (%listener)))
    (if (and (audio-source-spatial s) l)
        (multiple-value-bind (g p) (spatial-gain-pan (world-position l) (right l) (world-position s)
                                                     :min-distance (audio-source-min-distance s)
                                                     :max-distance (audio-source-max-distance s))
          (values (* v g) p))
        (values (f v) 0.0))))

(defun play-source (s)
  "Play S's clip from its start (stopping what it was playing)."
  (stop-source s)
  (when (audio-source-clip s)
    (multiple-value-bind (g p) (%source-gain-pan s)
      (setf (audio-source-voice s) (audio-play *audio-backend* (audio-source-clip s) :gain g :pan p
                                                                                  :loop (audio-source-loop s)))))
  s)

(defun stop-source (s)
  (when (audio-source-voice s) (audio-stop *audio-backend* (audio-source-voice s)) (setf (audio-source-voice s) nil))
  (dolist (v (audio-source-one-shots s)) (audio-stop *audio-backend* (car v)))
  (setf (audio-source-one-shots s) '())
  s)

(defun pause-source (s) (stop-source s))

(defun source-playing-p (s)
  (and (audio-source-voice s) (audio-playing-p *audio-backend* (audio-source-voice s))))

(defun play-one-shot (s clip &optional (volume-scale 1.0))
  "CLIP from S, over whatever else S plays, placed where S is while it lasts."
  (multiple-value-bind (g p) (%source-gain-pan s (* volume-scale (audio-source-volume s)))
    (push (cons (audio-play *audio-backend* clip :gain g :pan p) volume-scale) (audio-source-one-shots s))))

(defun play-clip-at-point (clip point &key (volume 1.0))
  "CLIP heard from POINT, once: an object made for it that goes when the clip ends."
  (let* ((go (make-game-object "One shot audio" :position point))
         (s (add-component go 'audio-source :clip clip :volume volume :spatial t)))
    (play-source s)
    (destroy go (audio-clip-length clip))
    s))

(defun %update-audio (scene)
  "Each frame: every playing source's gain and pan from where it is now, and the speaker fed."
  (dolist (s (%all-of-type 'audio-source scene))
    (when (%live-p s)
      (when (audio-source-voice s)
        (if (audio-playing-p *audio-backend* (audio-source-voice s))
            (multiple-value-bind (g p) (%source-gain-pan s)
              (audio-voice-set *audio-backend* (audio-source-voice s) :gain g :pan p))
            (setf (audio-source-voice s) nil)))
      (setf (audio-source-one-shots s)
            (loop for (v . k) in (audio-source-one-shots s)
                  when (audio-playing-p *audio-backend* v)
                    collect (multiple-value-bind (g p) (%source-gain-pan s (* k (audio-source-volume s)))
                              (audio-voice-set *audio-backend* v :gain g :pan p)
                              (cons v k))))))
  (audio-pump *audio-backend*))

(pushnew '%update-audio *late-frame-hooks*)
