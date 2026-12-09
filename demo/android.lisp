;;;; android.lisp -- stage's playground on Android, as vessel's Android app runs it:
;;;;
;;;;   demo/android-apk.sh IMAGE OUT.apk [test] [gpu-check]     (from a workspace: a checkout of every repo)
;;;;
;;;; The Mac's world is demo/kiln-world.lisp, Windows' demo/windows.lisp; this is Android's, as vessel's
;;;; hello3d-android.lisp is hello3d's: vessel's android-host.lisp answers what modus's Swift host answers there, and
;;;; OpenGL ES 3.1 draws (stage/kiln's GLSL).  The files come as the app's assets, beside this one, as a workspace
;;;; has them; they are loaded in stage.asd's order.  The thumbs walk and look; tap to throw.  An asset stage-scene
;;;; saying gpu-check draws demo/gpu-check.lisp's scene; an asset stage-test loads demo/android-test.lisp, which
;;;; checks the running game from the inside ("== " lines in logcat).  An asset stage-vr (android-apk.sh vr) puts it in
;;;; a headset when the app has one: a Quest's OpenXR runtime, or xrsim's (android-apk.sh vr xrsim).  An asset
;;;; stage-emissary (android-apk.sh emissary) names a relay: an emissary there evaluates its principals' requests in the
;;;; running game, between frames.

(defvar *workspace* (namestring (make-pathname :name nil :type nil :defaults *load-truename*)))
(defun workspace-file (rel) (concatenate 'string *workspace* rel))
(defun asset-text (name)
  (with-open-file (s (workspace-file name) :if-does-not-exist nil)
    (and s (string-trim '(#\Space #\Newline #\Return #\Tab) (read-line s nil "")))))

;; seal: a kiln world has it.  A bare image gets the two calls the components use, rather than loading seal and
;; what it needs (half a minute on a phone), as hello3d-android.lisp does.
(unless (find-package "SEAL")
  (defpackage #:seal (:use #:cl) (:export #:utf8-encode #:utf8-decode)))
(unless (fboundp 'seal:utf8-encode)
  (defun seal:utf8-encode (s)
    (let ((out (make-array (length s) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
      (loop for ch across s
            for c = (char-code ch)
            do (flet ((b (x) (vector-push-extend x out)))
                 (cond ((< c #x80) (b c))
                       ((< c #x800) (b (logior #xC0 (ash c -6))) (b (logior #x80 (logand c #x3F))))
                       ((< c #x10000) (b (logior #xE0 (ash c -12))) (b (logior #x80 (logand (ash c -6) #x3F)))
                        (b (logior #x80 (logand c #x3F))))
                       (t (b (logior #xF0 (ash c -18))) (b (logior #x80 (logand (ash c -12) #x3F)))
                          (b (logior #x80 (logand (ash c -6) #x3F))) (b (logior #x80 (logand c #x3F)))))))
      (coerce out '(simple-array (unsigned-byte 8) (*)))))
  (defun seal:utf8-decode (bytes &key (start 0) (end (length bytes)))
    (with-output-to-string (s)
      (let ((i start))
        (loop while (< i end)
              do (let* ((b (aref bytes i))
                        (more (cond ((>= b #xF0) 3) ((>= b #xE0) 2) ((>= b #xC0) 1) (t 0)))
                        (c (if (zerop more) b (logand b (ash #x3F (- more))))))
                   (incf i)
                   (dotimes (k more) (when (< i end) (setf c (logior (ash c 6) (logand (aref bytes i) #x3F))) (incf i)))
                   (write-char (code-char c) s)))))))

;; what the Mac world defines for the bridges: the frame hooks, and the term decoder's cursor
(defvar *kiln-frame-hooks* nil)
(defvar *term-cursor* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defun decode-ptr-addr ()
  (+ (modus-int::%gc-word-of *term-cursor* (modus-int::%conv-addr #x100050A0)) 7))
(load (workspace-file "modus/net/term.lisp"))

;; the host: vessel's Android bridge, then the calls stage/kiln makes -- the GPU, the controllers, the sound
(dolist (f '("android-jni" "android-host" "android-ui-widgets" "qr" "android-ui-app" "android-services"))
  (load (workspace-file (concatenate 'string "vessel/src/" f ".lisp"))))
(vessel-android:open-host)
;; a headset's app has no Android views, and their panel window would take the controllers' focus (close-panel says how)
(when (equal (asset-text "stage-vr") "vr") (vessel-android:close-panel))
(load (workspace-file "vessel/src/ios-swift.lisp"))
(vessel-android:install-bridge)
(dolist (f '("mac-window" "gpu" "gamepad" "sound" "xr"))
  (load (workspace-file (concatenate 'string "vessel/src/" f ".lisp"))))

;; STAGE: json-simple, the engine, its kiln platform, the demo's scenes -- each system's files in its .asd's order
(dolist (f '("json-simple/src/package" "json-simple/src/float" "json-simple/src/parse" "json-simple/src/write"
             "stage/src/package" "stage/src/math" "stage/src/core" "stage/src/routines" "stage/src/prefab"
             "stage/src/mesh" "stage/src/render" "stage/src/raster" "stage/src/input" "stage/src/audio"
             "stage/src/anim" "stage/src/particles" "stage/src/physics" "stage/src/obj" "stage/src/gltf"
             "stage/src/xr" "stage/src/xr-interact" "stage/src/font-data" "stage/src/text" "stage/src/app"
             "stage/kiln/kiln" "stage/demo/playground" "stage/demo/gpu-check"
             "stage/demo/storybook"))
  (load (workspace-file (concatenate 'string f ".lisp"))))

;; an asset stage-emissary (android-apk.sh emissary): the relay an emissary listens on.  Its principals' requests are
;; evaluated here, on the thread that draws, as a frame hook steps it -- so a form may touch the scene.  Loaded with
;; ASDF from the assets (about a minute on a Quest 2); if any of it fails, the game runs without it.
(defvar *emissary* nil)
(let ((relay (asset-text "stage-emissary")))
  (when relay
    (handler-case
        (progn
          (require :asdf)
          ;; each packed system's directory, as emissary's test/deps.lisp registers them (modus's ASDF has the
          ;; central registry, not the source-registry DSL)
          (dolist (dir (append (directory (workspace-file "*/")) (directory (workspace-file "ql/*/"))))
            (when (directory (merge-pathnames "*.asd" dir))
              (push dir asdf:*central-registry*)))
          (asdf:load-system "emissary")
          (setf *emissary* (funcall (find-symbol "MAKE-EMISSARY" "EMISSARY")
                                    :dir (workspace-file "emissary-config/") :relays (list relay)
                                    :handler (find-symbol "LOCAL-EVAL" "EMISSARY")))
          (funcall (find-symbol "EMISSARY-START" "EMISSARY") *emissary*)
          (funcall (find-symbol "EMISSARY-ANNOUNCE" "EMISSARY") *emissary*
                   (format nil "stage is up: ~a, eval in the running game"
                           (funcall (find-symbol "EMISSARY-NPUB" "EMISSARY") *emissary*)))
          (let ((step (find-symbol "EMISSARY-STEP" "EMISSARY")))
            (push (lambda () (funcall step *emissary* 0)) *kiln-frame-hooks*)))
      (error (e) (format t "~&stage: no emissary: ~a~%" e)))
    (finish-output)))

(when (asset-text "stage-test")
  (load (workspace-file "stage/demo/android-test.lisp")))
;; an asset stage-prof (android-apk.sh prof) says N: modus's tools/prof samples the game's own thread (:THREAD T, a
;; timer on its CPU clock) from frame 60 for N frames, every millisecond the kernel allows, into prof.samples and
;; prof.samples.jitmap in PROF-DIR.  "N wall" (STAGE_PROF_WALL=1) samples it in real time instead, waits included:
;; where a frame's time goes, the GPU's and the compositor's waits too.  Read them with modus's tools/prof/prof.py and
;; the image (or its symbol map).
;; The profile goes to the app's external files directory (/sdcard/Android/data/PACKAGE/files/, made by asking for it),
;; which adb pull reads on a retail headset or phone -- no root, no debuggable build; the workspace when there is none.
(defun prof-dir ()
  (or (ignore-errors
       (let* ((d (modus-jni:jcall modus-jni:+activity+ "getExternalFilesDir" "(Ljava/lang/String;)Ljava/io/File;" nil))
              (p (and d (modus-jni:jcall d "getAbsolutePath" "()Ljava/lang/String;"))))
         (when d (modus-jni:jfree d))
         (and (stringp p) (plusp (length p)) (concatenate 'string p "/"))))
      *workspace*))
(let* ((a (asset-text "stage-prof"))
       (n (and a (parse-integer a :junk-allowed t)))
       (wall (and a (search "wall" a) t)))
  (when n
    (load (workspace-file "modus/tools/prof/prof.lisp"))
    (let ((k 0) (path (concatenate 'string (prof-dir) "prof.samples")))
      (flet ((hook (scene)
               (declare (ignore scene))
               (incf k)
               (cond ((= k 60) (if wall
                                   (funcall (find-symbol "PROF-START" "MODUS-INT") path :thread t :usec 1000 :wall t)
                                   (funcall (find-symbol "PROF-START" "MODUS-INT") path :thread t :usec 1000))
                               (format t "~&stage: profiling ~d frames~:[~; (wall clock)~] into ~a~%" n wall path)
                               (finish-output))
                     ((= k (+ 60 n)) (funcall (find-symbol "PROF-STOP" "MODUS-INT"))
                                     (format t "~&stage: profile written: ~a~%" path) (finish-output)))))
        (setf stage:*late-frame-hooks* (append stage:*late-frame-hooks* (list #'hook)))))))
(format t "~&stage: starting~%")
(finish-output)
;; a headset paces the loop by its own frames and never waits on the screen's refresh (1008), which is what runs the
;; frame hooks: run them after each frame instead
(when (equal (asset-text "stage-vr") "vr")
  (setf stage:*on-frame* (lambda (scene) (declare (ignore scene)) (vessel-android::run-frame-hooks))))
(stage-demo:main :touch t :scene (let ((s (asset-text "stage-scene")))
                                   (cond ((equal s "gpu-check") :gpu-check) ((equal s "storybook") :storybook)
                                         (t :playground)))
                 :vr (equal (asset-text "stage-vr") "vr"))
