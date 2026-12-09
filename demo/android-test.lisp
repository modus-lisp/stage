;;;; android-test.lisp -- stage on Android, checked from the inside while it runs (demo/android.lisp loads it when
;;;; the app has the asset stage-test): after some frames the checks look at the engine and at the view's own pixels
;;;; (its TextureView's bitmap), each a line "== ok NAME" or "== FAIL NAME (detail)" in logcat, then
;;;; "== stage-android: N passed, M failed".  The game goes on running.

(defpackage #:stage-android-test (:use #:cl))
(in-package #:stage-android-test)

(defvar *passed* 0)
(defvar *failed* 0)
(defvar *frames* 0)
(defvar *started* nil)

(defun check (name ok &optional detail)
  (if ok (incf *passed*) (incf *failed*))
  (format t "~&== ~:[FAIL~;ok  ~] ~A~@[ ~S~]~%" ok name (and (not ok) detail))
  (finish-output))

(defun handles-of (kind)
  (loop for h being the hash-keys of vessel-android::*ctls* using (hash-value c)
        when (eq (vessel-android::ctl-kind c) kind) collect h))

(defun view-colours (view)
  "The distinct colours on a 9 x 9 grid across VIEW's pixels, its TextureView's bitmap (NIL: none yet)."
  (let* ((ctl (gethash view vessel-android::*ctls*))
         (tv (and ctl (vessel-android::ctl-view ctl)))
         (bm (and tv (modus-jni:jcall tv "getBitmap" "()Landroid/graphics/Bitmap;"))))
    (when bm
      (prog1 (let ((w (modus-jni:jcall bm "getWidth" "()I")) (h (modus-jni:jcall bm "getHeight" "()I")))
               (remove-duplicates
                (loop for i from 1 to 9
                      nconc (loop for j from 1 to 9
                                  collect (logand #xFFFFFF (modus-jni:jcall bm "getPixel" "(II)I"
                                                                            (floor (* i w) 10) (floor (* j h) 10)))))))
        (modus-jni:jfree bm)))))

(defun run-checks (seconds)
  (check "stage: the scene is up" (and stage:*scene* (plusp (hash-table-count (stage::%scene-objects stage:*scene*))))
         (and stage:*scene* (stage::scene-name stage:*scene*)))
  ;; four programs, each with three ways of blending: GLSL compiled and linked for every one
  (check "stage: twelve pipelines (GLSL)" (>= (length (handles-of :pipeline)) 12) (length (handles-of :pipeline)))
  (check "stage: the engine's frames" (>= (stage:frame-count) 150) (stage:frame-count))
  (let ((view (first (handles-of :gpu-view))))
    (check "stage: a GPU view" view)
    (when view
      (multiple-value-bind (w h) (kiln-gpu:gpu-view-size view)
        (check "stage: the view fills the screen" (and (> w 500) (> h 500)) (list w h)))
      (let ((colours (view-colours view)))
        ;; the sky, the fog, the floor, the crates, the lights: many colours, not one cleared one
        (check "stage: a scene in the view's pixels" (> (length colours) 12) (length colours)))))
  (format t "~&== stage: ~,1F frames a second~%" (/ 200 seconds))
  (format t "~&== stage-android: ~D passed, ~D failed~%" *passed* *failed*)
  (finish-output))

;; a frame hook (1008 runs them, stage's loop waiting on it each frame): the checks once 200 frames have gone by
(defun watch ()
  (case (incf *frames*)
    (1 (setf *started* (get-internal-real-time)))
    (201 (handler-case (run-checks (max 0.001 (/ (- (get-internal-real-time) *started*) internal-time-units-per-second)))
           (error (e) (check "stage: the checks ran" nil (princ-to-string e)))))))

(push 'watch cl-user::*kiln-frame-hooks*)

;; in a headset (android-apk.sh vr): the window's frames stop, so its checks do not run.  Instead each tenth frame
;; of the headset's says what the engine has from it: "== xr frame N: ..." in logcat.
(defvar *xr-frames* 0)
(defun xr-watch (scene)
  (declare (ignore scene))
  (when (stage:xr-active-p)
    (let ((n (incf *xr-frames*)))
      (when (or (<= n 2) (zerop (mod n 10)))
        (flet ((hand (h)
                 (let ((o (stage:xr-hand-object h)))
                   (list* (stage:xr-tracked-p h) (and o (stage:active-p o))
                          (and o (map 'list (lambda (x) (/ (round x 0.01) 100.0)) (stage:world-position o)))
                          (and (stage:xr-hand-tracking-p h)    ; a bare hand: its pinch and fist
                               (list :hand (/ (round (stage:xr-pinch h) 0.01) 100.0) (/ (round (stage:xr-fist h) 0.01) 100.0)))))))
          (format t "~&== xr frame ~D: ~(~S~) head ~S left ~S right ~S~%" n (stage:xr-status)
                  (map 'list (lambda (x) (/ (round x 0.01) 100.0)) (stage:world-position (stage:xr-head)))
                  (hand :left) (hand :right))
          (format t "~&== xr drawn ~S~%" (stage:render-stats))
          (finish-output))))))
(setf stage:*late-frame-hooks* (append stage:*late-frame-hooks* (list 'xr-watch)))
