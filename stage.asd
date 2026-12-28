;;;; stage.asd -- a game engine's backend in portable Common Lisp: scenes of game objects and components, math,
;;;; physics, rendering through a backend (kiln's GPU, or the software rasterizer), input, audio, animation,
;;;; particles, and glTF / OBJ assets.  Runs on SBCL and on Modus.

(defsystem "stage"
  :description "A Unity-like game engine backend in portable Common Lisp: game objects and components, transforms, physics, rendering backends, input, audio, animation, particles, glTF and OBJ."
  :author "ynniv"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("json-simple")
  :serial t
  :components ((:module "src" :serial t
                :components ((:file "package")
                             (:file "math")
                             (:file "core")
                             (:file "routines")
                             (:file "prefab")
                             (:file "mesh")
                             (:file "render")
                             (:file "raster")
                             (:file "input")
                             (:file "audio")
                             (:file "anim")
                             (:file "particles")
                             (:file "physics")
                             (:file "obj")
                             (:file "gltf")
                             (:file "xr")
                             (:file "xr-interact")
                             (:file "font-data")
                             (:file "text")
                             (:file "app")
                             (:file "cli"))))
  :in-order-to ((test-op (test-op "stage/test"))))

(defsystem "stage/test"
  :description "stage's offline tests: they signal an error if any check fails."
  :depends-on ("stage")
  :serial t
  :components ((:module "test" :serial t
                :components ((:file "check")
                             (:file "math-test")
                             (:file "core-test")
                             (:file "physics-test")
                             (:file "anim-test")
                             (:file "assets-test")
                             (:file "render-test")
                             (:file "text-test")
                             (:file "kiln-stub")
                             (:file "cli-test")
                             (:file "xr-test")))
               ;; kiln's backend, run against the stubs: its draws, constants, uploads and event decoding
               (:module "kiln" :components ((:file "kiln")))
               (:module "test-kiln" :pathname "test" :components ((:file "kiln-test")))
               ;; the playground, played headless: every part together
               (:module "demo" :serial t :components ((:file "playground") (:file "gpu-check") (:file "storybook")))
               (:module "test-demo" :pathname "test" :components ((:file "demo-test") (:file "storybook-test"))))
  :perform (test-op (o c) (uiop:symbol-call '#:stage-test '#:run-all)))

(defsystem "stage/kiln"
  :description "stage on kiln: kiln's GPU (Metal, Direct3D) draws, its window's events are the input, kiln-sound plays.  Load into a kiln image after vessel's gpu.lisp, sound.lisp and gamepad.lisp."
  :depends-on ("stage")
  :components ((:module "kiln" :components ((:file "kiln")))))

(defsystem "stage/desk"
  :description "stage on the bare desk: its shaders in Lisp, a scene on the whole screen.  Load after vessel's pc-kepler-gpu.lisp, sound.lisp and pc-game.lisp."
  :depends-on ("stage/kiln")
  :components ((:module "kiln" :serial t :components ((:file "shaders") (:file "desk")))))

(defsystem "stage/demo"
  :description "stage's playground: a physics playground walked through in the first person (demo/playground.lisp)."
  :depends-on ("stage")
  :components ((:module "demo" :serial t :components ((:file "playground") (:file "gpu-check") (:file "storybook")))))
