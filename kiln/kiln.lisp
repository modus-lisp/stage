;;;; kiln.lisp -- stage on kiln: its GPU (Metal, Direct3D 11, OpenGL ES) draws the scene, its window's events are
;;;; the input, kiln-sound plays the audio, kiln-pad reads the controllers.
;;;;
;;;; Loaded into a kiln image after vessel's gpu.lisp, sound.lisp and gamepad.lisp (a world file does so: see
;;;; demo/kiln-world.lisp), as the system "stage/kiln".  Then
;;;;
;;;;   (stage-kiln:start-kiln)               the platform made current: a GPU view filling the window
;;;;   (run-scene my-scene)               the loop, a frame each screen refresh
;;;;
;;;; THE SHADERS are written three times, Metal's, HLSL and GLSL ES (Android's OpenGL ES 3.1), and compute what
;;;; raster.lisp's SHADE-LIT computes: ambient, up to four lights (directional, point, spot) with Blinn-Phong
;;;; specular, emission, fog.  Their constants:
;;;;   index 1, FRAME   view_projection, eye, ambient (w: how many lights), fog (start end on -), fog colour, and
;;;;                    four lights: position (w: 0 directional, 1 point, 2 spot), colour (w: range), direction
;;;;                    (w: a spot's cosine)                                           -- 80 floats
;;;;   index 2, OBJECT  model, normal matrix, colour, emission, material (specular shininess two-sided -),
;;;;                    tiling (scale x y, offset x y)                                -- 48 floats
;;;;
;;;; CAMERAS: the first camera's pass clears the view; each later camera ends the pass before (not shown yet) and
;;;; begins its own, which keeps the picture and clears the depth, so a camera drawn later is in front of what the
;;;; ones before it drew.  A camera's viewport is its scissor rectangle (the frame's matrix already maps the camera
;;;; into it); its clear colour, for a later camera, is a quad over that rectangle.  The last pass shows the frame.
;;;; Blending per material (:ALPHA, :ADDITIVE; an opaque material replaces), a texture's FILTER and WRAP as its
;;;; sampler, and 32-bit indices past 65535 vertices: kiln-gpu's (vessel's gpu.lisp, from 2026-12-08).
;;;;
;;;; A HEADSET: (start-kiln-xr) after START-KILN, with vessel's xr.lisp loaded (kiln-xr: OpenXR -- SteamVR, Meta's
;;;; runtime, Virtual Desktop, a Quest's own).  The same backend draws each eye, its view switched to the eye's for
;;;; the frame; stage's xr.lisp does the rest.

(defpackage #:stage-kiln
  (:use #:cl #:stage)
  (:export #:start-kiln #:start-kiln-xr #:kiln-xr-device #:kiln-backend #:kiln-platform #:kiln-audio #:*shader-msl*
           #:*shader-hlsl* #:*shader-glsl* #:*shader-lisp* #:decode-event
           #:make-kiln-backend))

(in-package #:stage-kiln)

(defun %sys (n a b c) (cl-user::%kiln-sys n a b c))

;;; ---- the shaders -------------------------------------------------------------------------------------------------

(defparameter *shader-msl* "
#include <metal_stdlib>
using namespace metal;

struct Vertex { packed_float3 position; packed_float3 normal; packed_float2 uv; };
struct Light  { float4 position; float4 color; float4 direction; };
struct Frame  { float4x4 view_projection; float4 eye; float4 ambient; float4 fog; float4 fog_color; Light lights[4]; };
struct Object { float4x4 model; float4x4 normal_matrix; float4 color; float4 emission; float4 material; float4 tiling; };
struct Out    { float4 position [[position]]; float3 world; float3 normal; float2 uv; float4 color; };

vertex Out surface_vertex(uint id [[vertex_id]], device const Vertex *vertices [[buffer(0)]],
                          constant Frame &frame [[buffer(1)]], constant Object &object [[buffer(2)]]) {
    Vertex v = vertices[id];
    float4 world = object.model * float4(float3(v.position), 1.0);
    Out o;
    o.position = frame.view_projection * world;
    o.world = world.xyz;
    o.normal = (object.normal_matrix * float4(float3(v.normal), 0.0)).xyz;
    o.uv = float2(v.uv) * object.tiling.xy + object.tiling.zw;
    o.color = float4(1.0);
    return o;
}

// a particle: its colour in the normal, its alpha in u (u + 2 * round(alpha * 255)), as particles.lisp packs them
vertex Out particle_vertex(uint id [[vertex_id]], device const Vertex *vertices [[buffer(0)]],
                           constant Frame &frame [[buffer(1)]], constant Object &object [[buffer(2)]]) {
    Vertex v = vertices[id];
    float4 world = object.model * float4(float3(v.position), 1.0);
    float u = v.uv[0];
    float a = floor(u / 2.0);
    Out o;
    o.position = frame.view_projection * world;
    o.world = world.xyz;
    o.normal = float3(0.0, 0.0, 1.0);
    o.uv = float2(u - 2.0 * a, v.uv[1]);
    o.color = float4(float3(v.normal), a / 255.0);
    return o;
}

float3 fogged(constant Frame &frame, float3 world, float3 c) {
    if (frame.fog.z < 0.5) return c;
    float k = clamp((distance(world, frame.eye.xyz) - frame.fog.x) / max(1e-6, frame.fog.y - frame.fog.x), 0.0, 1.0);
    return mix(c, frame.fog_color.rgb, k);
}

float3 lit(constant Frame &frame, constant Object &object, float3 world, float3 n, float3 base) {
    float3 v = normalize(frame.eye.xyz - world);
    float3 c = frame.ambient.rgb * base;
    int count = int(frame.ambient.w);
    for (int i = 0; i < 4; i++) {
        if (i >= count) break;
        float3 l; float atten = 1.0;
        if (frame.lights[i].position.w < 0.5) {
            l = -frame.lights[i].direction.xyz;
        } else {
            float3 d = frame.lights[i].position.xyz - world;
            float dist = length(d);
            l = dist > 1e-6 ? d / dist : float3(0.0, 1.0, 0.0);
            float a = clamp(1.0 - dist / frame.lights[i].color.w, 0.0, 1.0);
            atten = a * a;
            if (frame.lights[i].position.w > 1.5) {
                float c0 = frame.lights[i].direction.w;
                atten *= smoothstep(c0, c0 + 0.2 * (1.0 - c0), dot(-l, frame.lights[i].direction.xyz));
            }
        }
        float ndl = max(dot(n, l), 0.0);
        if (ndl > 0.0 && atten > 0.0) {
            float3 h = normalize(l + v);
            float spec = object.material.x * pow(max(dot(n, h), 0.0), object.material.y);
            c += atten * frame.lights[i].color.rgb * (base * ndl + spec);
        }
    }
    return c;
}

fragment float4 lit_fragment(Out in [[stage_in]], bool front [[front_facing]],
                             constant Frame &frame [[buffer(1)]], constant Object &object [[buffer(2)]],
                             texture2d<float> picture [[texture(0)]], sampler s [[sampler(0)]]) {
    float4 t = picture.sample(s, in.uv) * object.color;
    float3 n = normalize(in.normal);
    if (!front && object.material.z > 0.5) n = -n;
    float3 c = lit(frame, object, in.world, n, t.rgb) + object.emission.rgb;
    return float4(fogged(frame, in.world, c), t.a);
}

fragment float4 unlit_fragment(Out in [[stage_in]], constant Frame &frame [[buffer(1)]],
                               constant Object &object [[buffer(2)]],
                               texture2d<float> picture [[texture(0)]], sampler s [[sampler(0)]]) {
    float4 t = picture.sample(s, in.uv) * object.color;
    return float4(fogged(frame, in.world, t.rgb + object.emission.rgb), t.a);
}

fragment float4 particle_fragment(Out in [[stage_in]], constant Object &object [[buffer(2)]],
                                  texture2d<float> picture [[texture(0)]], sampler s [[sampler(0)]]) {
    return picture.sample(s, in.uv) * object.color * in.color;
}

// lines, WIDTH pixels wide: each segment (a pair of points) a quad of six vertices, widened on the screen.
// object: model the whole transform to clip space, color the colour, material.x half the width in pixels and
// material.yz half the view's size in pixels.
struct LineOut { float4 position [[position]]; };
vertex LineOut line_vertex(uint id [[vertex_id]], device const packed_float3 *points [[buffer(0)]],
                           constant Object &lines [[buffer(2)]]) {
    uint seg = id / 6, corner = id % 6;
    float4 a = lines.model * float4(float3(points[seg * 2]), 1.0);
    float4 b = lines.model * float4(float3(points[seg * 2 + 1]), 1.0);
    LineOut o;
    float near = 1e-3;
    if (a.w < near && b.w < near) { o.position = float4(0.0, 0.0, -1.0, 1.0); return o; }
    if (a.w < near) a = mix(a, b, (near - a.w) / (b.w - a.w));
    if (b.w < near) b = mix(b, a, (near - b.w) / (a.w - b.w));
    float2 half_view = lines.material.yz;
    float2 d = b.xy / b.w * half_view - a.xy / a.w * half_view;
    float len = length(d);
    d = len > 1e-6 ? d / len : float2(1.0, 0.0);
    float2 normal = float2(-d.y, d.x) * lines.material.x;
    bool at_b = corner == 2 || corner == 4 || corner == 5;
    float side = (corner == 1 || corner == 2 || corner == 4) ? 1.0 : -1.0;
    float4 q = at_b ? b : a;
    o.position = float4(q.xy + normal * side / half_view * q.w, q.z, q.w);
    return o;
}
fragment float4 line_fragment(LineOut in [[stage_in]], constant Object &lines [[buffer(2)]]) {
    return lines.color;
}
")

(defparameter *shader-hlsl* "
// *SHADER-MSL*, for Direct3D 11: the same pipelines and constants.  Vertices are read from a raw buffer as Metal's
// shader reads a device pointer; matrices are column-major, as Metal's.
ByteAddressBuffer vertices : register(t0);
Texture2D picture : register(t8);
SamplerState picture_sampler : register(s0);
struct Light { float4 position; float4 color; float4 direction; };
cbuffer Frame : register(b1) { float4x4 view_projection; float4 eye; float4 ambient; float4 fog; float4 fog_color;
                               Light lights[4]; };
cbuffer Object : register(b2) { float4x4 model; float4x4 normal_matrix; float4 color; float4 emission; float4 material;
                                float4 tiling; };
cbuffer Draw : register(b13) { uint first_vertex; };

struct Out { float4 position : SV_Position; float3 world : TEXCOORD1; float3 normal : NORMAL; float2 uv : TEXCOORD0;
             float4 color : COLOR0; };

Out surface_vertex(uint vid : SV_VertexID) {
    uint at = (vid + first_vertex) * 32;
    float4 world = mul(model, float4(asfloat(vertices.Load3(at)), 1.0));
    Out o;
    o.position = mul(view_projection, world);
    o.world = world.xyz;
    o.normal = mul(normal_matrix, float4(asfloat(vertices.Load3(at + 12)), 0.0)).xyz;
    o.uv = asfloat(vertices.Load2(at + 24)) * tiling.xy + tiling.zw;
    o.color = float4(1, 1, 1, 1);
    return o;
}

Out particle_vertex(uint vid : SV_VertexID) {
    uint at = (vid + first_vertex) * 32;
    float4 world = mul(model, float4(asfloat(vertices.Load3(at)), 1.0));
    float2 uv = asfloat(vertices.Load2(at + 24));
    float a = floor(uv.x / 2.0);
    Out o;
    o.position = mul(view_projection, world);
    o.world = world.xyz;
    o.normal = float3(0, 0, 1);
    o.uv = float2(uv.x - 2.0 * a, uv.y);
    o.color = float4(asfloat(vertices.Load3(at + 12)), a / 255.0);
    return o;
}

float3 fogged(float3 world, float3 c) {
    if (fog.z < 0.5) return c;
    float k = saturate((distance(world, eye.xyz) - fog.x) / max(1e-6, fog.y - fog.x));
    return lerp(c, fog_color.rgb, k);
}

float3 lit(float3 world, float3 n, float3 base) {
    float3 v = normalize(eye.xyz - world);
    float3 c = ambient.rgb * base;
    int count = (int)ambient.w;
    [unroll] for (int i = 0; i < 4; i++) {
        if (i < count) {
            float3 l = -lights[i].direction.xyz;
            float atten = 1.0;
            if (lights[i].position.w > 0.5) {
                float3 d = lights[i].position.xyz - world;
                float dist = length(d);
                l = dist > 1e-6 ? d / dist : float3(0, 1, 0);
                float a = saturate(1.0 - dist / lights[i].color.w);
                atten = a * a;
                if (lights[i].position.w > 1.5) {
                    float c0 = lights[i].direction.w;
                    atten *= smoothstep(c0, c0 + 0.2 * (1.0 - c0), dot(-l, lights[i].direction.xyz));
                }
            }
            float ndl = max(dot(n, l), 0.0);
            if (ndl > 0.0 && atten > 0.0) {
                float3 h = normalize(l + v);
                float spec = material.x * pow(max(dot(n, h), 0.0), material.y);
                c += atten * lights[i].color.rgb * (base * ndl + spec);
            }
        }
    }
    return c;
}

float4 lit_fragment(Out i, bool front : SV_IsFrontFace) : SV_Target {
    float4 t = picture.Sample(picture_sampler, i.uv) * color;
    float3 n = normalize(i.normal);
    if (!front && material.z > 0.5) n = -n;
    return float4(fogged(i.world, lit(i.world, n, t.rgb) + emission.rgb), t.a);
}

float4 unlit_fragment(Out i) : SV_Target {
    float4 t = picture.Sample(picture_sampler, i.uv) * color;
    return float4(fogged(i.world, t.rgb + emission.rgb), t.a);
}

float4 particle_fragment(Out i) : SV_Target {
    return picture.Sample(picture_sampler, i.uv) * color * i.color;
}

struct LineOut { float4 position : SV_Position; };
LineOut line_vertex(uint vid : SV_VertexID) {
    uint id = vid + first_vertex;
    uint seg = id / 6, corner = id % 6;
    float4 a = mul(model, float4(asfloat(vertices.Load3(seg * 24)), 1.0));
    float4 b = mul(model, float4(asfloat(vertices.Load3(seg * 24 + 12)), 1.0));
    LineOut o;
    float nearw = 1e-3;
    if (a.w < nearw && b.w < nearw) { o.position = float4(0, 0, -1, 1); return o; }
    if (a.w < nearw) a = lerp(a, b, (nearw - a.w) / (b.w - a.w));
    if (b.w < nearw) b = lerp(b, a, (nearw - b.w) / (a.w - b.w));
    float2 half_view = material.yz;
    float2 d = b.xy / b.w * half_view - a.xy / a.w * half_view;
    float len = length(d);
    d = len > 1e-6 ? d / len : float2(1, 0);
    float2 normal = float2(-d.y, d.x) * material.x;
    bool at_b = corner == 2 || corner == 4 || corner == 5;
    float side = (corner == 1 || corner == 2 || corner == 4) ? 1.0 : -1.0;
    float4 q = at_b ? b : a;
    o.position = float4(q.xy + normal * side / half_view * q.w, q.z, q.w);
    return o;
}
float4 line_fragment(LineOut i) : SV_Target { return color; }
")

(defparameter *shader-glsl* "
// *SHADER-MSL*, for OpenGL ES 3.1 (Android): the same pipelines and constants, each a storage block at its index.
// The vertices are floats, read as Metal's shader reads a device pointer (8 a vertex; a line's points 3 each);
// matrices are column-major, as Metal's.  gl_VertexID counts from the draw's first vertex, as Metal's vertex_id.
// One module for every program: vessel compiles it per stage, the function named the stage's main.
struct Light { vec4 position; vec4 color; vec4 direction; };
layout(std430, binding = 0) readonly buffer Vertices { float v[]; };
layout(std430, binding = 1) readonly buffer Frame { mat4 view_projection; vec4 eye; vec4 ambient; vec4 fog;
                                                    vec4 fog_color; Light lights[4]; };
layout(std430, binding = 2) readonly buffer Object { mat4 model; mat4 normal_matrix; vec4 color; vec4 emission;
                                                     vec4 material; vec4 tiling; };
VARYING vec3 world_; VARYING vec3 normal_; VARYING vec2 uv_; VARYING vec4 color_;

vec3 at3(int i) { return vec3(v[i], v[i + 1], v[i + 2]); }

#ifdef VERTEX
void surface_vertex() {
    int at = gl_VertexID * 8;
    vec4 world = model * vec4(at3(at), 1.0);
    gl_Position = view_projection * world;
    world_ = world.xyz;
    normal_ = (normal_matrix * vec4(at3(at + 3), 0.0)).xyz;
    uv_ = vec2(v[at + 6], v[at + 7]) * tiling.xy + tiling.zw;
    color_ = vec4(1.0);
}

// a particle: its colour in the normal, its alpha in u (u + 2 * round(alpha * 255)), as particles.lisp packs them
void particle_vertex() {
    int at = gl_VertexID * 8;
    vec4 world = model * vec4(at3(at), 1.0);
    float u = v[at + 6];
    float a = floor(u / 2.0);
    gl_Position = view_projection * world;
    world_ = world.xyz;
    normal_ = vec3(0.0, 0.0, 1.0);
    uv_ = vec2(u - 2.0 * a, v[at + 7]);
    color_ = vec4(at3(at + 3), a / 255.0);
}

// lines, WIDTH pixels wide: each segment (a pair of points) a quad of six vertices, widened on the screen.
// object: model the whole transform to clip space, color the colour, material.x half the width in pixels and
// material.yz half the view's size in pixels.
void line_vertex() {
    int seg = gl_VertexID / 6, corner = gl_VertexID % 6;
    vec4 a = model * vec4(at3(seg * 6), 1.0);
    vec4 b = model * vec4(at3(seg * 6 + 3), 1.0);
    world_ = vec3(0.0); normal_ = vec3(0.0, 0.0, 1.0); uv_ = vec2(0.0); color_ = vec4(1.0);
    float near = 1e-3;
    if (a.w < near && b.w < near) { gl_Position = vec4(0.0, 0.0, -1.0, 1.0); return; }
    if (a.w < near) a = mix(a, b, (near - a.w) / (b.w - a.w));
    if (b.w < near) b = mix(b, a, (near - b.w) / (a.w - b.w));
    vec2 half_view = material.yz;
    vec2 d = b.xy / b.w * half_view - a.xy / a.w * half_view;
    float len = length(d);
    d = len > 1e-6 ? d / len : vec2(1.0, 0.0);
    vec2 normal = vec2(-d.y, d.x) * material.x;
    bool at_b = corner == 2 || corner == 4 || corner == 5;
    float side = (corner == 1 || corner == 2 || corner == 4) ? 1.0 : -1.0;
    vec4 q = at_b ? b : a;
    gl_Position = vec4(q.xy + normal * side / half_view * q.w, q.z, q.w);
}
#endif

#ifdef FRAGMENT
layout(binding = 0) uniform sampler2D picture;
layout(location = 0) out vec4 frag;

vec3 fogged(vec3 world, vec3 c) {
    if (fog.z < 0.5) return c;
    float k = clamp((distance(world, eye.xyz) - fog.x) / max(1e-6, fog.y - fog.x), 0.0, 1.0);
    return mix(c, fog_color.rgb, k);
}

vec3 lit(vec3 world, vec3 n, vec3 base) {
    vec3 v = normalize(eye.xyz - world);
    vec3 c = ambient.rgb * base;
    int count = int(ambient.w);
    for (int i = 0; i < 4; i++) {
        if (i >= count) break;
        vec3 l; float atten = 1.0;
        if (lights[i].position.w < 0.5) {
            l = -lights[i].direction.xyz;
        } else {
            vec3 d = lights[i].position.xyz - world;
            float dist = length(d);
            l = dist > 1e-6 ? d / dist : vec3(0.0, 1.0, 0.0);
            float a = clamp(1.0 - dist / lights[i].color.w, 0.0, 1.0);
            atten = a * a;
            if (lights[i].position.w > 1.5) {
                float c0 = lights[i].direction.w;
                atten *= smoothstep(c0, c0 + 0.2 * (1.0 - c0), dot(-l, lights[i].direction.xyz));
            }
        }
        float ndl = max(dot(n, l), 0.0);
        if (ndl > 0.0 && atten > 0.0) {
            vec3 h = normalize(l + v);
            float spec = material.x * pow(max(dot(n, h), 0.0), material.y);
            c += atten * lights[i].color.rgb * (base * ndl + spec);
        }
    }
    return c;
}

void lit_fragment() {
    vec4 t = texture(picture, uv_) * color;
    vec3 n = normalize(normal_);
    if (!gl_FrontFacing && material.z > 0.5) n = -n;
    frag = vec4(fogged(world_, lit(world_, n, t.rgb) + emission.rgb), t.a);
}

void unlit_fragment() {
    vec4 t = texture(picture, uv_) * color;
    frag = vec4(fogged(world_, t.rgb + emission.rgb), t.a);
}

void particle_fragment() { frag = texture(picture, uv_) * color * color_; }

void line_fragment() { frag = color; }
#endif
")

;;; ---- the backend -------------------------------------------------------------------------------------------------

(defstruct (gpu-mesh (:conc-name gm-)) vertices indices count indexed version)

(defclass kiln-backend (backend)
  ((view :initarg :view :accessor %view)
   (pipelines :initform (make-hash-table :test 'equal) :reader %pipelines :documentation "(program . blend) to it.")
   (meshes :initform (make-hash-table :test 'eq) :reader %meshes)
   (textures :initform (make-hash-table :test 'eq) :reader %textures)
   (white :initform nil :accessor %white)
   (clear-quad :initform nil :accessor %clear-quad)
   (pass :initform nil :accessor %pass)
   (frame :initform nil :accessor %frame)
   (frame-floats :initform nil :accessor %frame-floats)
   (camera-index :initform 0 :accessor %camera-index)
   (pipeline :initform nil :accessor %pipeline)
   (scratch :initform '() :accessor %scratch :documentation "This frame's line buffers, given back at its end.")
   (width :initform 0 :accessor %width) (height :initform 0 :accessor %height)))

(defvar *shader-lisp* nil "The same in Lisp, for a GPU that takes that: kiln/shaders.lisp sets it.")

(defun %shader-source ()
  (ecase (kiln-gpu:gpu-language) (:msl *shader-msl*) (:hlsl *shader-hlsl*) (:glsl *shader-glsl*)
    (:lisp (or *shader-lisp* (error "stage-kiln: this GPU takes shaders in Lisp: load the system stage/desk")))))

(defparameter *programs* '((:lit "surface_vertex" "lit_fragment")
                            (:unlit "surface_vertex" "unlit_fragment")
                            (:particle "particle_vertex" "particle_fragment")
                            (:lines "line_vertex" "line_fragment"))
  "The shader's programs: (name vertex-function fragment-function).")

(defun make-kiln-backend (&key (view (kiln-gpu:gpu-view 0 0 0 0)) hdr)
  "A backend drawing into VIEW (a GPU view filling the window unless given); HDR asks for extended range."
  (let ((b (make-instance 'kiln-backend :view view)) (shader (kiln-gpu:gpu-shader (%shader-source))))
    (unless shader (error "stage-kiln: the shaders did not compile (see the log)"))
    (when hdr (kiln-gpu:gpu-view-hdr view t))
    ;; a pipeline for each program and each way of blending it is drawn with
    (loop for (name vertex fragment) in *programs*
          do (dolist (blend '(:none :alpha :add))
               (setf (gethash (cons name blend) (%pipelines b))
                     (or (kiln-gpu:gpu-pipeline shader vertex fragment :blend blend)
                         (error "stage-kiln: the ~(~A~) pipeline did not build" name)))))
    (setf (%white b) (kiln-gpu:gpu-texture (make-array 4 :element-type '(unsigned-byte 8) :initial-element 255) 1 1))
    b))

(defun %floats-of (&rest parts)
  "One single-float vector of PARTS: numbers and vectors."
  (let ((out (make-array (loop for p in parts sum (if (numberp p) 1 (length p))) :element-type 'single-float)) (i 0))
    (declare (type (simple-array single-float (*)) out) (type fixnum i))
    (dolist (p parts out)
      (cond ((numberp p) (setf (aref out i) (float p 1.0)) (incf i))
            ;; a float vector, the usual part: a typed copy (an ACROSS loop is generic, so slow on Modus)
            ;; spelled out: a compound TYPEP costs ~250 ns on Modus, this ~100 ns
            ((and (vectorp p) (eq (array-element-type p) 'single-float) (not (adjustable-array-p p))
                  (not (array-has-fill-pointer-p p)) (null (array-displacement p)))
             (let ((v p))
               (declare (type (simple-array single-float (*)) v))
               (dotimes (k (length v)) (setf (aref out (+ i k)) (aref v k)))
               (incf i (length v))))
            (t (loop for x across p do (setf (aref out i) (float x 1.0)) (incf i)))))))

;; The mesh draw's constants, the same layout %FLOATS-OF made of them (MODEL, its normal matrix,
;; color, emission, 0, specular, shininess, two-sided, 0, tiling, offset) without its &REST and its
;; per-part dispatch: a draw's cost on Modus.
(defun %mesh-constants (model material)
  (let ((out (make-array 48 :element-type 'single-float :initial-element 0.0))
        (m model) (inv (mat4-inverse model)))
    (declare (type (simple-array single-float (*)) out m inv))
    (dotimes (k 16) (setf (aref out k) (aref m k)))
    ;; the normal matrix, the inverse transposed as it is copied
    (dotimes (r 4)
      (dotimes (c 4) (setf (aref out (+ 16 (* r 4) c)) (aref inv (+ (* c 4) r)))))
    (flet ((put (v at n)
             (declare (type fixnum at n))
             (dotimes (k (min n (length v))) (setf (aref out (+ at k)) (float (elt v k) 1.0)))))
      (put (material-color material) 32 4)
      (put (material-emission material) 36 3)
      (setf (aref out 40) (float (material-specular material) 1.0)
            (aref out 41) (float (material-shininess material) 1.0)
            (aref out 42) (if (eq (material-cull material) :none) 1.0 0.0))
      (put (material-tiling material) 44 2)
      (put (material-offset material) 46 2))
    out))

(defun %frame-constants (frame view-projection)
  (let* ((lights (frame-lights frame))
         (fog (frame-fog frame))
         (parts (list view-projection (frame-eye frame) 1.0 (frame-ambient frame) (length lights)
                      (if fog (first fog) 0) (if fog (second fog) 1) (if fog 1 0) 0
                      (if fog (third fog) (vec3 0 0 0)) 1.0)))
    (dotimes (i 4)
      (let ((l (nth i lights)))
        (setf parts
              (append parts
                      (if l
                          (list (frame-light-position l) (ecase (frame-light-kind l) (:directional 0) (:point 1) (:spot 2))
                                (frame-light-color l) (frame-light-range l)
                                (frame-light-direction l) (frame-light-spot-cos l))
                          (list 0 0 0 0  0 0 0 1  0 0 -1 1))))))
    (apply #'%floats-of parts)))

(defmethod backend-begin-frame ((b kiln-backend))
  (multiple-value-bind (w h) (kiln-gpu:gpu-view-size (%view b))
    (setf (%width b) w (%height b) h (%camera-index b) 0 (%pass b) nil (%pipeline b) nil)
    (and (plusp w) (plusp h) (values w h))))

(defun %use (b name &optional (blend :alpha))
  (unless (and (eq (car (%pipeline b)) name) (eq (cdr (%pipeline b)) blend))
    (kiln-gpu:gpu-use (%pass b) (gethash (cons name blend) (%pipelines b)))
    (setf (%pipeline b) (cons name blend))
    ;; the frame's constants with each pipeline, as a backend may not keep them across a change
    (when (%frame-floats b) (kiln-gpu:gpu-constants (%pass b) (%frame-floats b) 1))))

(defun %rgb (c)
  "The colour C (a vec3, 0..1) as #xRRGGBB."
  (flet ((byte8 (x) (round (* 255 (clampf x 0.0 1.0)))))
    (+ (* 65536 (byte8 (vx c))) (* 256 (byte8 (vy c))) (byte8 (vz c)))))

(defun %scissor (b frame)
  "FRAME's camera's viewport (0..1 from the top left) as the scissor rectangle, in pixels."
  (let* ((vp (frame-viewport frame)) (w (%width b)) (h (%height b))
         (x0 (round (* w (vx vp)))) (y0 (round (* h (vy vp))))
         (x1 (round (* w (+ (vx vp) (vz vp))))) (y1 (round (* h (+ (vy vp) (vw vp))))))
    (kiln-gpu:gpu-scissor (%pass b) x0 y0 (max 0 (- x1 x0)) (max 0 (- y1 y0)))))

(defmethod backend-begin-camera ((b kiln-backend) frame)
  (let ((first (zerop (%camera-index b))))
    (if first
        (setf (%pass b) (kiln-gpu:gpu-pass-begin (%view b) :clear (if (eq (frame-clear frame) :none)
                                                                      0
                                                                      (%rgb (frame-clear-color frame)))))
        ;; a later camera: the picture so far kept, the depth cleared, in a pass of its own
        (when (%pass b)
          (kiln-gpu:gpu-pass-end (%pass b) :present nil)
          (setf (%pass b) (kiln-gpu:gpu-pass-begin (%view b) :clear nil))))
    (when (%pass b)
      (setf (%frame b) frame (%frame-floats b) (%frame-constants frame (frame-view-projection frame)) (%pipeline b) nil)
      (%scissor b frame)
      ;; a later camera's own clear colour: a quad over its viewport, behind everything it will draw
      (when (and (not first) (eq (frame-clear frame) :color))
        (%clear-viewport b frame)))
    (incf (%camera-index b))))

(defun %clear-viewport (b frame)
  (let* ((vp (frame-viewport frame))
         (x0 (- (* 2 (vx vp)) 1)) (x1 (- (* 2 (+ (vx vp) (vz vp))) 1))
         (y0 (- 1 (* 2 (+ (vy vp) (vw vp))))) (y1 (- 1 (* 2 (vy vp))))
         (quad (stage:make-mesh :positions (list x0 y0 0.5  x1 y0 0.5  x1 y1 0.5  x0 y1 0.5)
                                :normals '(0 0 1 0 0 1 0 0 1 0 0 1) :indices '(0 1 2 0 2 3)))
         (mat (make-material :shader :unlit :color (let ((c (frame-clear-color frame))) (list (vx c) (vy c) (vz c)))
                             :cull :none :depth :none :transparent nil))
         (saved (%frame-floats b)))
    ;; drawn in clip space: the frame's matrix the identity for this one draw
    (setf (%frame-floats b) (%frame-constants frame (mat4-identity)) (%pipeline b) nil)
    (backend-draw-mesh b quad mat (mat4-identity))
    (backend-release b quad)
    (setf (%frame-floats b) saved (%pipeline b) nil)))

(defun %upload-mesh (b mesh)
  (let ((g (gethash mesh (%meshes b))))
    (when (and g (/= (gm-version g) (mesh-version mesh)))
      (kiln-gpu:gpu-free (gm-vertices g)) (kiln-gpu:gpu-free (gm-indices g))
      (setf g nil))
    (or g
        (setf (gethash mesh (%meshes b))
              ;; GPU-INDICES makes 32-bit indices when a mesh has more than 65536 vertices
              (make-gpu-mesh :vertices (kiln-gpu:gpu-buffer (mesh-vertices mesh))
                             :indices (kiln-gpu:gpu-indices (mesh-indices mesh))
                             :count (mesh-index-count mesh) :indexed t :version (mesh-version mesh))))))

(defun %upload-texture (b tex)
  (if (null tex)
      (%white b)
      (let ((e (gethash tex (%textures b))))
        (if (and e (= (cdr e) (texture-version tex)))
            (car e)
            (let ((h (kiln-gpu:gpu-texture (texture-rgba tex) (texture-width tex) (texture-height tex))))
              (setf (gethash tex (%textures b)) (cons h (texture-version tex)))
              h)))))

(defmethod backend-draw-mesh ((b kiln-backend) mesh material model)
  (let ((pass (%pass b)))
    (when (and pass (plusp (mesh-index-count mesh)))
      (let ((g (%upload-mesh b mesh))
            (shader (case (material-shader material) ((:unlit :particle) (material-shader material)) (t :lit))))
        (%use b shader (cond ((eq (material-blend material) :additive) :add)
                             ((or (material-transparent material) (eq shader :particle)) :alpha)
                             (t :none)))
        (kiln-gpu:gpu-depth pass (if (and (material-transparent material) (eq (material-depth material) :test-and-write))
                                     :test
                                     (material-depth material)))
        (kiln-gpu:gpu-cull pass (material-cull material))
        (kiln-gpu:gpu-bind pass (gm-vertices g) 0)
        (let ((tex (material-texture material)))
          (kiln-gpu:gpu-bind-texture pass (%upload-texture b tex) 0
                                     :filter (if (and tex (eq (texture-filter tex) :nearest)) :nearest :linear)
                                     :wrap (if (and tex (eq (texture-wrap tex) :clamp)) :clamp :repeat)))
        (kiln-gpu:gpu-constants pass (%mesh-constants model material) 2)
        (if (gm-indexed g)
            (kiln-gpu:gpu-draw-indexed pass (gm-indices g) (gm-count g))
            (kiln-gpu:gpu-draw pass (gm-count g)))))))

(defmethod backend-draw-lines ((b kiln-backend) points color width model)
  (let ((pass (%pass b)) (n (floor (length points) 6)))
    (when (and pass (plusp n))
      (let ((buf (kiln-gpu:gpu-buffer (coerce points '(simple-array single-float (*)))))
            (frame (%frame b)))
        (push buf (%scratch b))
        (%use b :lines :alpha)
        (kiln-gpu:gpu-depth pass :test)
        (kiln-gpu:gpu-cull pass :none)
        (kiln-gpu:gpu-bind pass buf 0)
        (kiln-gpu:gpu-constants pass (%floats-of (mat4* (frame-view-projection frame) model)
                                                 (mat4-identity) color (vec4 0 0 0 0)
                                                 (/ width 2.0) (/ (%width b) 2.0) (/ (%height b) 2.0) 0.0
                                                 (vec4 1 1 0 0))
                                2)
        (kiln-gpu:gpu-draw pass (* 6 n))))))

(defmethod backend-end-frame ((b kiln-backend))
  (when (%pass b) (kiln-gpu:gpu-pass-end (%pass b)) (setf (%pass b) nil))
  (mapc #'kiln-gpu:gpu-free (%scratch b))
  (setf (%scratch b) '()))

(defmethod backend-release ((b kiln-backend) (mesh mesh))
  (let ((g (gethash mesh (%meshes b))))
    (when g
      (kiln-gpu:gpu-free (gm-vertices g)) (kiln-gpu:gpu-free (gm-indices g))
      (remhash mesh (%meshes b)))))

;;; ---- audio: kiln-sound -------------------------------------------------------------------------------------------

(defclass kiln-audio (audio-backend)
  ((samples :initform (make-hash-table :test 'eq) :reader %samples
            :documentation "Each clip's samples at kiln-sound's rate, made once.")))

(defun %at-rate (b clip)
  (or (gethash clip (%samples b))
      (setf (gethash clip (%samples b))
            (let ((s (audio-clip-samples clip)) (from (audio-clip-rate clip)) (to kiln-sound:*rate*))
              (if (= from to)
                  s
                  ;; linear resampling, once
                  (let* ((n (max 1 (round (* (length s) (/ to from))))) (out (make-array n :element-type 'single-float)))
                    (dotimes (i n out)
                      (let* ((x (* i (/ from to))) (i0 (min (1- (length s)) (floor x))) (i1 (min (1- (length s)) (1+ i0))))
                        (setf (aref out i) (float (lerpf (aref s i0) (aref s i1) (- x (floor x))) 1.0))))))))))

(defmethod audio-play ((b kiln-audio) clip &key (gain 1.0) (pan 0.0) loop)
  (kiln-sound:play (%at-rate b clip) :gain gain :pan pan :loop loop))
(defmethod audio-voice-set ((b kiln-audio) voice &key (gain 1.0) (pan 0.0))
  (kiln-sound:voice-set voice :gain gain :pan pan))
(defmethod audio-stop ((b kiln-audio) voice) (kiln-sound:voice-stop voice))
(defmethod audio-playing-p ((b kiln-audio) voice) (kiln-sound::voice-live voice))
(defmethod audio-pump ((b kiln-audio)) (kiln-sound:sound-pump))

;;; ---- the window's events -----------------------------------------------------------------------------------------

(defun %signed20 (v) (if (logbitp 19 v) (- v #x100000) v))

(defvar *typed-release* '() "Keys a phone's keyboard pressed (type 4): let go next frame.")
(defvar *pointer-mask* 0 "A Mac pointer's buttons as last seen (type 12).")

(defun decode-event (e)
  "One window event E (pseudo-syscall 1004's) into *INPUT*."
  (let ((type (ldb (byte 8 40) e)) (x (ldb (byte 20 0) e)) (y (ldb (byte 20 20) e)))
    (case type
      ((8 9 4) (let* ((ks (ldb (byte 40 0) e)) (key (keysym-key ks)))
                 (when key (input-key key (/= type 9)))
                 (when (/= type 9)
                   (when (and (<= 32 ks 126)) (input-text (string (code-char ks))))
                   (when (and key (= type 4)) (push key *typed-release*)))))
      ;; a finger or the pointer, down / dragged / up, and the pointer moving with no button
      (1 (input-mouse-move x y) (input-mouse-button :left t) (input-touch 0 :began x y))
      (2 (input-mouse-move x y) (input-touch 0 :moved x y))
      (3 (input-mouse-move x y) (input-mouse-button :left nil) (input-touch 0 :ended x y))
      (5 (input-mouse-move x y))
      ;; a Mac's pointer with its buttons: 1 left, 2 middle, 4 right, 8 16 the wheel up and down, 32 64 sideways
      (12 (let ((mask (ldb (byte 8 48) e)))
            (input-mouse-move x y)
            (loop for (bit button) in '((1 :left) (2 :middle) (4 :right))
                  do (unless (eq (logtest bit mask) (logtest bit *pointer-mask*))
                       (input-mouse-button button (logtest bit mask))))
            (when (logtest 8 mask) (input-scroll 0 1))
            (when (logtest 16 mask) (input-scroll 0 -1))
            (when (logtest 32 mask) (input-scroll -1 0))
            (when (logtest 64 mask) (input-scroll 1 0))
            (setf *pointer-mask* (logand mask 7))))
      ;; a held pointer's motion
      (13 (input-mouse-delta (%signed20 x) (%signed20 y)))
      ;; a finger of its own: its slot and phase
      (14 (input-touch (ldb (byte 4 48) e) (case (ldb (byte 2 52) e) (0 :began) (1 :moved) (t :ended)) x y)))))

;;; ---- the platform ------------------------------------------------------------------------------------------------

(defclass kiln-platform (platform)
  ((last :initform nil :accessor %last)
   (pad :initform (make-array 19 :element-type 'single-float :initial-element 0.0) :reader %pad)))

(defmethod platform-start ((p kiln-platform) scene)
  (declare (ignore scene))
  (setf (%last p) (get-internal-real-time)))

(defparameter *pad-buttons* '(:a :b :x :y :left-shoulder :right-shoulder :left-stick :right-stick :menu :options :home))
(defparameter *pad-axes* '(:left-x :left-y :right-x :right-y :left-trigger :right-trigger :dpad-x :dpad-y))

(defmethod platform-poll ((p kiln-platform))
  (dolist (k *typed-release*) (input-key k nil))
  (setf *typed-release* '())
  (loop for e = (%sys 1004 0 0 0) until (zerop e) do (decode-event e))
  (ignore-errors (kiln-swift:swift-pump))                 ; the native controls' events
  (when (find-package '#:kiln-pad)
    (dotimes (i (min 4 (kiln-pad:pad-count)))
      (if (kiln-pad:pad-read i (%pad p))
          (input-gamepad i (loop for a in *pad-axes* append (list a (kiln-pad:pad-axis (%pad p) a)))
                         (remove-if-not (lambda (b) (kiln-pad:pad-button (%pad p) b)) *pad-buttons*))
          (input-gamepad i nil nil))))
  t)

(defmethod platform-delta ((p kiln-platform))
  (let* ((now (get-internal-real-time))
         (dt (/ (- now (or (%last p) now)) (float internal-time-units-per-second))))
    (setf (%last p) now)
    dt))

(defmethod platform-wait ((p kiln-platform)) (%sys 1008 34 0 0))      ; the screen's next refresh

(defun start-kiln (&key hdr (clear #x1d2a3c))
  "Make kiln the platform: a GPU view filling the window, kiln-sound if there is a speaker, the pointer lock.
   Returns the platform."
  (%sys 1002 0 (+ (%sys 1001 0 0 0) (* (%sys 1001 1 0 0) 65536)) clear)   ; under the view, until it draws
  (%sys 1003 0 0 0)
  (let ((p (make-instance 'kiln-platform :backend (make-kiln-backend :hdr hdr))))
    (when (and (find-package '#:kiln-sound) (kiln-sound:sound-open))
      (setf *audio-backend* (make-instance 'kiln-audio)))
    (when (find-package '#:kiln-mac)
      (setf *cursor-lock-hook* (lambda (on) (ignore-errors (uiop:symbol-call '#:kiln-mac '#:window-pointer-lock on)))))
    (setf *platform* p)))

;;; ---- a headset: kiln-xr ------------------------------------------------------------------------------------------

(defmacro %xr (name &rest args)
  "vessel's kiln-xr NAME, found when called (xr.lisp is loaded after this, or not at all)."
  `(funcall (find-symbol ,(string name) '#:kiln-xr) ,@args))

(defclass kiln-xr-device (xr-device)
  ((backend :initarg :backend :reader %xr-backend)
   (window-view :initarg :window-view :reader %xr-window-view)))

(defmethod xr-device-frame ((d kiln-xr-device)) (%xr #:xr-frame))
(defmethod xr-device-eye-count ((d kiln-xr-device)) (%xr #:xr-eye-count))
(defmethod xr-device-eye ((d kiln-xr-device) i into) (%xr #:xr-eye i into))
(defmethod xr-device-hand ((d kiln-xr-device) i into) (%xr #:xr-hand i into))
(defmethod xr-device-hand-joints ((d kiln-xr-device) i into)
  ;; a vessel from before hand tracking has no XR-HAND-JOINTS: no bare hands
  (let ((f (find-symbol "XR-HAND-JOINTS" '#:kiln-xr)))
    (and f (fboundp f) (funcall f i into))))
(defmethod xr-device-eye-backend ((d kiln-xr-device) i)
  (let ((v (%xr #:xr-eye-view i)) (b (%xr-backend d)))
    (when v (setf (%view b) v) b)))
(defmethod xr-device-frame-end ((d kiln-xr-device))
  (setf (%view (%xr-backend d)) (%xr-window-view d))
  (%xr #:xr-frame-end))
(defmethod xr-device-session ((d kiln-xr-device))
  ;; a vessel from before xr-session (December 2026) cannot say: focused, never recentred
  (let ((f (find-symbol "XR-SESSION" '#:kiln-xr)))
    (if (and f (fboundp f))
        (multiple-value-bind (state recenters) (funcall f)
          (if state (values state recenters) (values :focused 0)))
        (values :focused 0))))
(defmethod xr-device-haptic ((d kiln-xr-device) i amplitude seconds) (%xr #:xr-haptic i amplitude seconds))
(defmethod xr-device-stop ((d kiln-xr-device))
  (setf (%view (%xr-backend d)) (%xr-window-view d))
  (%xr #:xr-stop))
(defmethod xr-device-name ((d kiln-xr-device)) (or (%xr #:xr-runtime) "OpenXR"))

(defun start-kiln-xr (&key (name "stage") (space :stage) (platform *platform*))
  "A headset, when there is one (an OpenXR runtime with a headset on it, vessel's xr.lisp loaded): it becomes *XR*,
   drawn by PLATFORM's backend (START-KILN's), and RUN-SCENE draws for it.  The device, or NIL: no headset, and the
   window goes on as it was."
  (unless (and platform (typep (platform-backend platform) 'kiln-backend))
    (error "stage-kiln: START-KILN first"))
  (when (and (find-package '#:kiln-xr) (%xr #:xr-start :name name :space space))
    (let ((b (platform-backend platform)))
      (setf *xr* (make-instance 'kiln-xr-device :backend b :window-view (%view b)))
      (format t "~&stage: headset on ~A, ~(~A~) space~%" (xr-device-name *xr*) (%xr #:xr-space))
      (finish-output)
      *xr*)))
