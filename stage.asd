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
                             (:file "app"))))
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
                             (:file "render-test"))))
  :perform (test-op (o c) (uiop:symbol-call '#:stage-test '#:run-all)))
