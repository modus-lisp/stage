# stage

A game engine's backend in portable Common Lisp, shaped like Unity's: scenes of game objects with
components, transforms, physics, rendering, input, audio, animation, particles and assets. There is no editor or
UI; you build scenes in code. Runs on SBCL and on Modus. Draws through
kiln's GPU (Metal on the Mac and iPhone, Direct3D 11 on Windows, OpenGL ES on Android,
our own driver on a PC with an NVIDIA Kepler card and no system under it) or through its own software rasterizer.

```lisp
(make-scene "Hello")
(let ((cam (make-game-object "Camera" :position (vec3 0 1 6) :tag "MainCamera")))
  (add-component cam 'camera)
  (add-component cam 'audio-listener))
(let ((sun (make-game-object "Sun" :euler (list (rad -50) (rad 30) 0))))
  (add-component sun 'light))
(create-primitive :plane :scale 2)                        ; a mesh, a renderer, a collider
(let ((ball (create-primitive :sphere :position (vec3 0 4 0) :material (make-material :color #xE04040))))
  (add-component ball 'rigidbody))

(defcomponent spinner () ((speed 2.0)))                   ; a component: fields, initargs, accessors
(defmethod update ((s spinner))
  (rotate s (vec3 0 1 0) (* (spinner-speed s) (delta-time))))

(run-scene *scene*)                                       ; on kiln's window, once stage/kiln is loaded
(run-scene *scene* :platform (make-headless-platform :frames 120 :backend (make-raster-backend 640 360)))
```

## What is in it

| File | What it does | Unity's |
|---|---|---|
| `src/math.lisp` | vec2/3/4, quaternions, column-major mat4, rays, AABBs, planes, frustums, intersections, `smooth-damp` | `Vector3`, `Quaternion`, `Matrix4x4`, `Mathf`, `Bounds`, `Ray`, `Plane` |
| `src/core.lisp` | scenes, game objects, transforms (parenting, local/world, `look-at`, `rotate-around`), `defcomponent`, the lifecycle (`awake` `start` `update` `fixed-update` `late-update` `on-enable` `on-disable` `on-destroy`), tags, layers, messages, events, time | `GameObject`, `Transform`, `MonoBehaviour`, `Time`, `SendMessage` |
| `src/routines.lisp` | coroutines as combinators: `wait`, `wait-until`, `seq`, `par`, `race`, `repeat`, `each-frame` | coroutines, `WaitForSeconds` |
| `src/prefab.lisp` | `instantiate` (a deep copy with remapped references), object specs, saving and loading scenes, named assets | prefabs, `Instantiate`, scenes on disk |
| `src/mesh.lisp` | meshes (8 floats a vertex), primitives (cube plane quad sphere cylinder cone capsule torus), textures, materials (`:lit` `:unlit` `:particle`) | `Mesh`, `Texture2D`, `Material` |
| `src/render.lisp` | cameras (perspective, orthographic, viewports, depth order), lights (directional, point, spot), mesh and line renderers, frustum culling, sorting, debug lines, `screen-point-to-ray`; the backend protocol | `Camera`, `Light`, `MeshRenderer`, `LineRenderer`, `Gizmos`, `Screen` |
| `src/raster.lisp` | the software rasterizer: clipping, perspective-correct texturing, depth, blending, the reference lighting (Blinn-Phong, fog) | |
| `src/input.lisp` | keys, mouse, touches, game controllers, virtual axes and buttons (`axis :horizontal`), the held pointer | `Input`, the Input Manager |
| `src/audio.lisp` | clips (tone, pluck, noise), sources (spatial: roll-off and pan), the listener, one-shots | `AudioSource`, `AudioListener`, `AudioClip` |
| `src/physics.lisp` | rigidbodies, sphere/box/capsule/plane colliders, triggers, collision callbacks with contacts, friction, bounciness, kinematic bodies, `raycast`, overlaps, the character controller, spring joints, layer masks | `Rigidbody`, colliders, `Physics.Raycast`, `CharacterController` |
| `src/anim.lisp` | easing, tweens, curves (Hermite, linear, step), clips of tracks, the animation component with crossfades and events | `AnimationCurve`, `Animation`, tweening |
| `src/particles.lisp` | particle systems: rate, bursts, shapes, colour and size over life, gravity, drag, world or local space | `ParticleSystem` |
| `src/obj.lisp`, `src/gltf.lisp` | OBJ + MTL and glTF 2.0 (`.gltf`, `.glb`; meshes, materials, the node tree, animations) as prefabs | model import |
| `src/xr.lisp` | virtual reality: the `xr-rig` (a play area whose head and hands follow the headset's), both eyes drawn from the head with the headset's own projections, the controllers (`xr-trigger`, `xr-button-down`, `xr-aim-ray`, `xr-haptic`) and as gamepad 0; the device protocol, and a simulated headset for tests | XR Interaction Toolkit's XR Origin, `InputDevices` |
| `src/xr-interact.lisp` | hands at work in a headset: `xr-grabbable` (the grip takes it, near or from `reach` metres; let go, it is thrown with the hand's speed and spin), `xr-pointer` (a beam; `on-pointer-enter`/`-exit`/`-down`/`-up`/`-click`), `xr-locomotion` (smooth walking or a teleport arc, snap or smooth turning about the head) | XR Interaction Toolkit's Grab Interactable, Ray Interactor, Teleportation and Snap Turn |
| `src/text.lisp` | words in the scene: `text-panel` draws text (wrapped, aligned, any colour, with or without a backing) into a texture on a quad, again only when it changes; `text-width`, `text-lines`, `face-toward`. The face is Liberation Sans, baked by `tools/make-font.lisp` into `src/font-data.lisp` | TextMeshPro |
| `src/app.lisp` | the loop: a platform's events, a step, a picture; the headless platform | the player loop |
| `kiln/kiln.lisp` | stage on kiln: Metal and HLSL shaders, uploads cached by version, events, kiln-sound, kiln-pad | |

## The demo

`demo/playground.lisp` puts every part of stage into one scene. You walk around in the first person, and there is
a stack of crates to knock down. Balls you throw bounce, spark and knock. There is a lift driven by an animation
clip, a goal that counts what lands in it, a fountain, three kinds of light, fog and a minimap drawn by a second
camera. The tests play it headless, and the suite fails if any of it stops working.

```sh
bin/stage render playground --frames 120          # playground.ppm, two seconds in
```

## The storybook

`demo/storybook.lisp` shows every part of stage a station at a time, round a hub whose board lists them: objects and
transforms, materials, lights, physics, triggers and raycasts, the character controller, animation, particles,
routines, prefabs, sound, assets (OBJ and glTF), cameras, input, text, and a headset's hands. Each station's sign says
what it shows and how; its buttons do things. One scene for a window, glass and a headset:

- window: W A S D walk, the mouse looks (a click holds the pointer, Esc lets go); 1-9, 0, Y-P and V go to a station,
  Tab the next, H the hub; E presses the button in the middle of the view (or click one while the pointer is free);
  F shows the frame's numbers.
- glass: the left thumb walks, the right looks; tap a button to press it; tap a top corner for the last or next station.
- headset: either trigger points and presses; the grip takes things; the left stick aims a teleport, the right turns;
  the frame's numbers are on the left wrist.

`(stage-demo:main :scene :storybook)` runs it on kiln; `STAGE_SCENE=storybook` on Windows; `storybook` after the APK's
name in `android-apk.sh` (with `vr` for a Quest). The tests play it headless, every button pressed.

### On a screen

You run these by hand: they need a window and a GPU, so they are not part of `bin/test`.

- **Mac / iPhone** (kiln): `kiln mac build --app=stage && kiln mac run --app=stage`, or
  `kiln ios sim --app=stage --install`. `kiln-app.sh` names the world, `demo/kiln-world.lisp`.
  On glass, the left thumb walks and the right one looks; tap to throw.
  `VESSEL_SNAPSHOT=frame.ppm` writes the 120th frame, read back from the GPU, and another each time you
  `touch frame.ppm.next`. It works where a screen capture comes out black.
- **Windows** (modus.exe, Direct3D 11): `modus.exe --script stage\demo\windows.lisp` from a workspace.
- **Android** (OpenGL ES, GLSL): `sh stage/demo/android-apk.sh IMAGE stage.apk` packs `demo/android.lisp`, the files
  it loads and modus's Linux AArch64 CLI (IMAGE) into an APK, with vessel's `host/android/build-apk.sh`; then
  `adb install stage.apk`. Thumbs as on glass. `test` after the APK's name adds `demo/android-test.lisp`, which checks
  the running game from the inside (`== ` lines in logcat); `gpu-check` draws the scene below instead.
- **A bare PC** (kiln's desk, an NVIDIA Kepler card, shaders in Lisp): `kiln t420 --x64 --with=stage ...` puts Playground
  on the desk's root menu; `(stage-kiln:run-on-desk 'make-my-scene)` runs another. F12 leaves it. `kiln/shaders.lisp`
  holds the shaders; `sbcl --script test/shaders-test.lisp` checks them against the rasterizer, given vessel beside
  this repo.

On kiln's GPU each camera after the first gets its own render pass, scissored to its viewport. Materials blend
opaque, alpha or additive, and textures keep their filter (linear or nearest) and wrap (repeat or clamp). A mesh past
65535 vertices gets 32-bit indices. This needs a vessel with `gpu-scissor` (December 2026 or later).

`demo/gpu-check.lisp` is a scene to compare the two renderers. It has a nearest, clamped texture, a sphere with
32-bit indices, additive particles and two extra cameras. Draw it with `bin/stage render gpu-check`, and on Windows
with `STAGE_SCENE=gpu-check` (`VESSEL_SNAPSHOT=file.ppm` saves frame 120, as on the Mac and iPhone).

### In a headset

stage plays in VR through OpenXR (vessel's kiln-xr), so one build reaches:
- SteamVR: Index, Vive, and a Quest over Steam Link;
- Meta's PC runtime: a Quest over Link or Air Link;
- Virtual Desktop;
- a Quest's own runtime, as a standalone app (OpenGL ES): `sh stage/demo/android-apk.sh IMAGE stage-vr.apk vr`
  makes the APK, with the Khronos loader and a Quest manifest. Sideload it with `adb install`.

While the headset is on but its system menu (or the Guardian) has the controllers, the session is `:visible`, not
`:focused` (`xr-session-state`, `xr-focused-p`), and the scene stands still (`*xr-pause-unfocused*`). A recentre (the
user holds the Oculus button) calls `*xr-recenter-hooks*`. On a Quest, vessel also asks for sustained-high CPU and GPU
clocks (`MODUS_XR_PERF`) and fixed foveated rendering (`MODUS_XR_FOVEATION`, 0 to 3, 2 by default).

Put the Khronos loader, `openxr_loader.dll`, beside modus.exe. `demo/windows.lisp` then plays the playground in the
headset when there is one, and in the window otherwise (`STAGE_VR=0` keeps the window). In the headset:
- the left stick walks where you look;
- the right stick flicks a 30° turn;
- A jumps;
- the right trigger throws a ball from your hand;
- the grip picks a ball up, the hand at it or aiming at it from up to 4 m; let go and it flies;
- the left hand points a beam: its trigger makes the ball it rests on hop.

Put a controller down and, where the headset tracks hands (a Quest; SteamVR with an Index), the bare hand stands in
for it: a fist is the grip (it picks things up), a pinch is the trigger (it presses what the beam rests on), and the
beam comes from the shoulder through the hand. The rig draws dots at the hand's joints; `xr-hand-joint-position`,
`xr-pinch` and `xr-fist` read them.

A game adds the rig where the play area's floor should be:

```lisp
(add-component player 'xr-rig :flat-camera nil)   ; NIL: the window has its own camera
(stage-kiln:start-kiln-xr)                         ; after START-KILN: the headset, or NIL
(run-scene scene)                                  ; each frame the headset's, both eyes drawn
```

And what the hands do:

```lisp
(add-component cup 'xr-grabbable)                  ; the grip takes it; let go, it is thrown
(add-component cup 'xr-grabbable :reach 3.0)       ; ... and from 3 m off it comes to the hand
(add-component rig-object 'xr-pointer)             ; a beam from the right hand; the trigger presses
(defmethod on-pointer-click ((b my-button) hand hit) ...)
(add-component rig-object 'xr-locomotion :move :teleport)  ; or :smooth; :turn :snap or :smooth
```

Without a headset this has been tested against xrsim, vessel's OpenXR runtime with no hardware. xrsim takes scripted
head and controller motion, writes frames out as pictures, and was run under Khronos's validation layer, on Windows
with WARP. The Android build was run against xrsim's GLES build on an arm64 Cuttlefish
(`android-apk.sh IMAGE OUT.apk vr xrsim`): the same script gave the same walking, throwing and turning as on
Windows. Two things differ there and are still open: some floor near the viewer is blurred, and the controllers
(about 40 cm from the eye) are not drawn until the player walks. With the eye's near plane at 0.1 instead of 0.05
they are drawn. It may be SwiftShader; a real Quest will tell. `bin/test` plays
the playground in a simulated headset. It has not been run on a real headset yet.

## Commands

```
bin/stage render INPUT [OUTPUT] [--size WxH] [--frames N] [--yaw DEG] [--pitch DEG]
```

Draws a glTF / OBJ model (framed from the front and above) or the playground into a PPM, with the software
rasterizer. Where the workspace has [pigment](https://github.com/modus-lisp/pigment), the pictures models carry are
decoded too.

`bin/test` runs every offline test: about 550 checks, a few seconds on SBCL and on Modus.

## Conventions

- Right-handed, +Y up, forward is -Z (as glTF; Unity's Z is flipped).
- Angles are in radians (`rad`, `deg` convert). Euler angles are applied Z, then X, then Y, as Unity applies them.
- Vectors are `single-float` arrays, and the functions that end in `!` write into their first argument.
- Unity's `transform.position` is `world-position` here (CL has `position`).

## What it does not do (yet)

- No skinned meshes or morph targets: glTF skins load in their bind pose, with a warning.
- No shadows, render-to-texture or post-processing.
- VR draws no desktop mirror while the headset is on, and has no passthrough or room-scale walking of the
  character's collider.
- Text is one face (Liberation Sans) at one size, drawn into a texture: no bold or italic, no kerning, no
  right-to-left or shaping. Characters outside ASCII and a few punctuation marks show as `?`.
- Modus runs stage's code about 7 to 10 times slower than SBCL. Headless, a playground frame (42 objects, physics and
  the render's command list) takes 0.9 ms on SBCL, 6.4 ms on Modus x64 and 11.8 ms on Modus arm64 on a Raspberry
  Pi 5, which is just inside a headset's 72 Hz frame (13.9 ms) before the GPU's time. Cuttlefish's software GL draws
  far slower than that, so a Quest's own GPU has not been measured yet.
- Physics has no sleeping and no continuous collision detection. A rigidbody's inertia comes from its first
  collider.
- The Metal shader has not been compiled here (there is no Mac toolchain on the build box). The HLSL has been
  checked with glslang.

## License

MIT. `src/font-data.lisp` holds glyphs of Liberation Sans, under the SIL Open Font License 1.1
(`src/LICENSE-Liberation.txt`).
