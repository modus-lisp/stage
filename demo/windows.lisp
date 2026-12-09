;;;; windows.lisp -- stage's playground on Windows, run by modus.exe:
;;;;
;;;;   modus.exe --script stage\demo\windows.lisp          (from a workspace: a checkout of every repo, `kiln sync')
;;;;
;;;; The Mac's world is demo/kiln-world.lisp; this is its Windows counterpart, as vessel's hello3d-windows.lisp is
;;;; hello3d's: vessel's win-host.lisp answers what modus's Swift and Objective-C host answers there, and Direct3D 11
;;;; draws (stage/kiln's HLSL).  VESSEL_WORKSPACE names the workspace; else it is the directory above stage.
;;;; STAGE_SCENE=gpu-check draws demo/gpu-check.lisp's scene instead of the playground, STAGE_SCENE=storybook
;;;; demo/storybook.lisp's.
;;;;
;;;; A HEADSET: when an OpenXR runtime has one (SteamVR -- a Quest over Steam Link --, Meta's runtime over Link or Air
;;;; Link, Virtual Desktop), the playground is played in it; the Khronos loader, openxr_loader.dll, beside modus.exe
;;;; (or KILN_OPENXR_LOADER names it).  STAGE_VR=0: the window only.  STAGE_FRAMES=N quits after N frames.

(defvar *workspace*
  (let ((w (modus-int::%cli-getenv "VESSEL_WORKSPACE")))
    (if (and w (> (length w) 0))
        (if (member (char w (1- (length w))) '(#\/ #\\)) w (concatenate 'string w "/"))
        (namestring (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*))))))

(defun workspace-file (rel) (concatenate 'string *workspace* rel))

(dolist (repo '("seal" "natrium" "cl-transport" "pigment" "scribe" "stencil" "webp-pure" "png-pure" "cram"
                "brotli-pure" "gesso" "reel" "json-simple" "stage"))
  (push (workspace-file (concatenate 'string repo "/")) asdf:*central-registry*))
(asdf:load-system "seal")
(asdf:load-system "pigment")

;; what the Mac world defines for the bridges: the frame hooks, and the term decoder's cursor
(defvar *kiln-frame-hooks* nil)
(defvar *term-cursor* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defun decode-ptr-addr ()
  (+ (modus-int::%gc-word-of *term-cursor* (modus-int::%conv-addr #x100050A0)) 7))
(load (workspace-file "modus/net/term.lisp"))

(load (workspace-file "vessel/src/win-host.lisp"))
(load (workspace-file "vessel/src/win-xr.lisp"))
(vessel-windows:open-window "Stage" 1280 800)

(load (workspace-file "vessel/src/ios-swift.lisp"))
(vessel-windows:install-bridge)
(dolist (f '("mac-window" "gpu" "gamepad" "sound" "xr"))
  (load (workspace-file (concatenate 'string "vessel/src/" f ".lisp"))))
(setf kiln-sound:*cushion* 4800)        ; waveOut keeps more latency than AudioQueue: 100 ms ahead, as hello3d's

(asdf:load-system "stage/kiln")
(load (workspace-file "stage/demo/playground.lisp"))
(load (workspace-file "stage/demo/gpu-check.lisp"))
(load (workspace-file "stage/demo/storybook.lisp"))

;; THE GENERATIONAL COLLECTOR, as hello3d-windows.lisp turns it on: everything loaded becomes an old space, so a
;; frame's collection copies only what the frames since made.  VESSEL_GC=plain keeps the plain collector.
(unless (equal (modus-int::%cli-getenv "VESSEL_GC") "plain")
  (handler-case (modus:gc-tenure :promote nil)
    (error (e) (format t "~&stage: gc tenure failed: ~A~%" e))))

(let ((n (ignore-errors (parse-integer (modus-int::%cli-getenv "STAGE_FRAMES")))) (frame 0))
  (when n (setf stage:*on-frame* (lambda (scene) (declare (ignore scene)) (when (>= (incf frame) n) (stage:quit-scene))))))

(stage-demo:main :scene (let ((s (modus-int::%cli-getenv "STAGE_SCENE")))
                          (cond ((equal s "gpu-check") :gpu-check) ((equal s "storybook") :storybook) (t :playground)))
                 :vr (not (equal (modus-int::%cli-getenv "STAGE_VR") "0")))
