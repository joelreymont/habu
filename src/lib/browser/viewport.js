// viewport.js - the browser viewer as a component. mount runs a Habu Wasm
// module's turns (turn.js) on the main thread, holds its meshes on the GPU
// and draws their instances with WebGPU on the caller's canvas, and sends the
// canvas's pointer, wheel, key and size to the module, with a resize turn at
// mount and at each change of the drawing buffer's size or of devicePixelRatio.
// The caller owns the page: nothing here looks up the DOM, and every other
// record reaches the caller through a callback.
//
//   mount(canvas, { Module, module, fetch, rpc, onTree, onToolbar, onText, onSvg,
//     onInput, onLabels, onBusy }) -> Promise<viewport>
//   Module                 turn.js's Module class, which the caller imports
//   module                 the module's URL, fetched with fetch
//   fetch(url, init)       window.fetch's contract; the module, and every
//                          fetch, post and request record, go through it
//   rpc(method, paramsJSON) an rpc record's method and params JSON text ->
//                          Promise of { text, binary }; a rejection is a
//                          transport failure
//   onTree(tree, reveal)   a tree record's checked object and the index of
//                          the entry to bring into view, or -1 (turn.js)
//   onToolbar(entries)     a toolbar record's checked entries (turn.js), held
//                          until the next; [] removes the toolbar
//   onText(text, error)    a text record, error false; a failure after mount
//                          resolved, error true (it is also logged)
//   onSvg(bytes, painted)  an svg record's copied bytes, shown in place of the
//                          canvas, whose visibility it hides, and painted(),
//                          which the caller calls once the image is decoded,
//                          to be painted with no further wait, or has failed
//                          to decode (page.js svg); null, and no painted, when
//                          a draw removes the shown image
//   onInput(enabled)       true first, then each input record
//   onLabels(placed)       after each draw, labels and svg record and each
//                          resize: the held labels record's labels (turn.js)
//                          whose points the last draw's matrix takes inside
//                          the clip volume, in its order, each {text, x, y},
//                          x and y in CSS pixels from the canvas's top-left at
//                          its size then, so labels follow a resize the module
//                          draws nothing after; [] before the first draw and
//                          while an SVG shows
//   onBusy(busy, mark, fault) each change of mount's rest machine (below):
//                          true on entering busy; false on entering rest, or
//                          in rest on a settled record of another mark or
//                          fault, with the shown mark (turn.js record 22) of
//                          the settled record that rest is for, a bigint, and
//                          whether it shows a fault in that mark's place;
//                          never called for a module that sends no settled
//                          record
//
//   viewport.post(event)   { kind: "typed", text }, { kind: "control", key,
//                          act }, { kind: "scrolled", first, count }, { kind:
//                          "key", key } or { kind: "set", key, text }: the
//                          field's submitted text, a tree entry's key and its
//                          act, "select", "open" or "close" (turn.js's control
//                          event), the first index and count of the tree
//                          entries the page shows with its margin (turn.js's
//                          scrolled event), which holds the view busy until a
//                          later settled of 1 (onBusy),
//                          a toolbar entry's key, sent by its button, its menu
//                          item or its shortcut, a key turn with no
//                          modifiers, or a toolbar range's or text entry's key
//                          and value (turn.js's set event); the promise settles
//                          when the turn has, its failure already reported
//                          through onText
//   viewport.load(scene)   a load turn (turn.js) of the scene's bytes, an
//                          ArrayBuffer or Uint8Array; settles as post does
//   viewport.focus(ids), viewport.highlight(ids)
//                          a focus or highlight turn of ids, an array of
//                          strings of 32 hex digits whose pairs are an
//                          identity's 16 bytes in order; [] clears. A
//                          malformed id throws before any turn; settles as
//                          post does
//   viewport.notify(method, paramsJSON)
//                          a notified turn of a host notification; settles as
//                          post does
//   viewport.file(file)    a file turn of a File, numbered from 1 and kept for
//                          the module's reads; settles as post does
//   viewport.hit(x, y)     a Promise of whether the last draw shows a pickable
//                          instance or marker under the canvas's CSS pixel x,
//                          y: the renderer's pick of the device pixel a pointer
//                          event there reaches; false before any draw, while an
//                          image stands in the canvas's place, and outside the
//                          canvas
//   viewport.dispose()     removes the listeners, clears the after timers,
//                          aborts the outstanding fetches, releases the GPU
//                          device and ends the module; no callback runs after
//                          it, a later reply runs no turn, and the canvas can
//                          be mounted again
//
// An after record's tick is sent once its ms have passed while the document is
// visible, or else at the next visibilitychange to visible. A read record reads
// File.slice(offset, offset + length) of its numbered File.
//
// mount resolves once the start turn has begun and the GPU device exists; it
// rejects, having released what it took, if WebGPU, the module's fetch or its
// instantiation fails. The module starts while the device is made, so fetch
// and rpc may be called before mount resolves, but the onTree, onToolbar,
// onText, onSvg, onInput, onLabels and onBusy calls made until then are held, in call
// order, and delivered in a task queued as it resolves, so after every promise
// reaction that follows the resolution, a caller's await among them; a failed
// mount drops them.

// A vertex is a held mesh's four u16, x, y and z on the mesh's grid, which
// the instance's 3x4 transform (four float32x3 columns) takes to world, then
// clip from the matrix, and its face; then its normal, two snorm16 of the
// octahedral encoding, which the cofactor matrix of the transform's 3x3, the
// inverse transpose times its determinant, takes to world: the sign of the
// determinant keeps a mirroring transform's normal outward, and a normal the
// cofactor matrix maps to zero, one perpendicular to the grid axis a flat 3x3
// collapses, falls back to the triangle's own normal. A face is its
// triangle's first vertex's. A fragment is selected when the instance's flags
// bit 0 is set or, with an offset not 0xFFFFFFFF, bit face % 32 of highlight
// word offset + face / 32 is set; a selected fragment's paint is mixed toward
// a mark chosen by the paint's Rec. 709 luma, of its encoded bytes. fs then
// shades in linear light: the paint, decoded from sRGB, is a glTF
// metallic-roughness surface lit by a studio, env, and a directional key
// light, keyed, along env's key softbox: its diffuse light is the sky and
// rim's and keyed's alone, and the softbox lights only its reflections. It is
// tone-mapped by Khronos PBR Neutral and encoded to sRGB, the only encoding,
// since the preferred canvas format is never an -srgb one. The key light and
// its softbox are fixed in the view's own right, up and back, toward the
// viewer's upper left, as a CAD view lights a model. The rest of the studio,
// its sky and rim, is fixed in view's right, up and back, the studio's: with
// no ground they are the view's own, so the studio turns with the camera;
// with a ground they are the ground record's (turn.js), up its normal, which
// the sky keeps, and right and back turning about it with the camera, a
// turntable. view also holds the key's x, y and z in the studio's axes
// (viewed).
// V points from the fragment toward view's eye, a point when its w is 1 and
// a direction when 0. The normal is turned toward V: meshes are drawn
// without culling and may be open. hit, after vs, marks the nearest fragment
// in pick's one texel, with 1 in its fourth channel to tell a hit from the
// clear. cut is the section (turn.js record 20) the last draw held: its plane
// n, d and its cap's paint, encoded r, g, b and 1, or all zeros for none,
// which keeps every point. fs, hit and stamp discard a fragment at p where
// n·p + d < 0; while a section is held, fs paints the cap's colour, unlit, on
// a fragment whose triangle faces away from V, the triangle's own normal
// turned to the side of its vertex normal, unless that normal is zero. A
// marker's fragment (flags bit 2) is neither discarded nor capped.
// The key casts the instances' soft shadow on the ground: caster draws every
// instance but the markers, cast-only (flags bit 1) or not, into the map,
// SHADOW_SIDE square, by
// light.clip, whose x and y run along the key softbox's tangents and cover
// M, the ground record's, and whose depth runs away from the key over the
// casters' nearest to farthest key z; stamp, its fragment, sets in marks,
// for every surface, the height slices it covers in its texel; halve ORs
// each level of marks' 2x2 texels into the next, up to one texel; seen finds,
// at half the canvas's size, the share V of the softbox the ground sees past
// the casters, as the share of its rays through the slices that clear them
// (clearing, traced), into shade, and those rays' bits into clears; and
// ground draws the catcher, the quad light.corners on the plane, whose
// fragment, shadow, reads V there. Slice k
// of 64 holds the heights T 2^((k - 64) / 10) to T 2^((k - 63) / 10), T the
// casters' greatest height, and slice 0 every height below. The main pass, a
// pick's probe and so the depth occlude's view test reads take only the instances
// whose bits 1 and 2 are clear; a marker pass after each takes the markers,
// against a depth of its own cleared to 1, so a marker is drawn and picked
// over every other instance and hides nothing from occlude. The fit is the ground
// record's, never the instances', so an instance
// outside the view still shades the ground in view, and the map's texel is
// the same whichever instances a module sends. The ground is not in the map: the
// plane's depth at light x, y is light.ground.x x + light.ground.y y +
// light.ground.z, light.reach.xy is the softbox's half extents in light x
// and y per unit of depth and light.reach.z T in units of depth;
// light.reach.w is 0. A caster below the plane neither shades it nor hides
// one above it from the key. The catcher reads white times
// (sky(up, 1) + key V) / (sky(up, 1) + key), key the key's irradiance on the
// ground over π, as keyed's Lambert term takes it, which V scales, in linear
// light and not tone-mapped, so an unshadowed ground reads white as the
// clear does.
// occlude's key test draws each box's 256 footprints, one per ray m of turn
// k, the ground whose ray can cross it, into the quarter target, the top left
// of shade's attachment a quarter its width and height, whose pixel q stands
// for shade's pixel 4 q + place(k), the one of its 4x4 block whose turn is k;
// crossed passes there when the ray's bit in clears is set and it crosses the
// box; a box whose eight corners all lie on the side cut cuts away has none.
// box draws one occlude box per instance, under the camera's matrix, as the
// 12 triangles of its faces:
// vertex k takes corner corners[k], whose bit j picks the highest coordinate j
// in place of the lowest. A box whose eight corners all lie on the side cut
// cuts away draws nothing: every vertex lies outside clip space. Else a box
// whose corners' clip z lie on both sides of 0, the near plane, draws the
// full-viewport quad at depth 0 from vertices 0 to 5 in place of its faces,
// which that plane can cut away while the box's inside is in view.
//
// KEY is the key light's direction and KEY_BOX its softbox's half extents,
// per unit along KEY, in the view's own coordinates. SHADOW_SIDE is the
// shadow map's side, a power of two: a fixed side keeps the shadow's error,
// a texel over its distance, and its cost the same on every canvas.
const KEY = [-0.4, 0.6, 0.7];
const KEY_BOX = [0.45, 0.27];
const SHADOW_SIDE = 1024;
const ALL_CLEAR = 0xFFFF; // clears' bits for a pixel's 16 rays all clear
const MARKER = 4; // an instance's flags bit 2: it is drawn over the model
const SHADER = `
@group(0) @binding(0) var<uniform> clip: mat4x4<f32>;
@group(0) @binding(1) var<storage, read> words: array<u32>;

struct View {
  eye: vec4<f32>,
  right: vec4<f32>,
  up: vec4<f32>,
  back: vec4<f32>,
  key: array<vec4<f32>, 3>, // the key's x, y and z in right, up and back
}

@group(0) @binding(2) var<uniform> view: View;

struct Light {
  clip: mat4x4<f32>,
  corners: array<vec4<f32>, 4>,
  ground: vec4<f32>,
  reach: vec4<f32>,
}

@group(0) @binding(3) var<uniform> light: Light;
// marks, tree and grid are one buffer as caster, halve and seen use it.
@group(0) @binding(4) var<storage, read_write> marks: array<atomic<u32>>;
@group(0) @binding(5) var<storage, read_write> tree: array<u32>;
@group(0) @binding(6) var<uniform> halved: u32; // the level halve writes
@group(0) @binding(7) var<storage, read> grid: array<vec2<u32>>;
@group(0) @binding(8) var shade: texture_2d<f32>;
@group(0) @binding(9) var filtered: sampler;
@group(0) @binding(10) var clears: texture_2d<u32>;

struct Cut {
  plane: vec4<f32>,
  paint: vec4<f32>,
}

@group(0) @binding(11) var<uniform> cut: Cut;

// The caster pass's mesh: its vertices, three u32 each as the vertex buffer
// holds them, and its triangles' u16 indices, two to a u32.
@group(1) @binding(0) var<storage, read> verts: array<u32>;
@group(1) @binding(1) var<storage, read> tris: array<u32>;

const PI = 3.14159265358979;
const SIDE = ${SHADOW_SIDE}u;
const TOP = ${Math.log2(SHADOW_SIDE)}u; // marks' level of one texel
const NUDGE = 0.002; // how far ahead of t traced looks a cell up, in texels

struct Vertex {
  @location(0) grid: vec4<u32>,
  @location(1) c0: vec3<f32>,
  @location(2) c1: vec3<f32>,
  @location(3) c2: vec3<f32>,
  @location(4) c3: vec3<f32>,
  @location(5) tag: vec3<u32>, // the instance's id, flags and offset
  @location(6) octahedral: vec2<f32>,
  @location(7) paint: vec4<f32>, // r, g, b and the 0 byte
  @location(8) surface: vec2<f32>, // metallic, roughness
  @location(9) origin: vec3<u32>, // the mesh's origin (record 13)
}

// @invariant: vs, the pick's vs and caster place a vertex at the same clip
// position for the same grid position, columns and matrix.
struct Corner {
  @builtin(position) @invariant at: vec4<f32>,
  @location(0) n: vec3<f32>,
  @location(1) @interpolate(flat) face: u32,
  @location(2) @interpolate(flat) bits: vec2<u32>,
  @location(3) @interpolate(flat) paint: vec3<f32>,
  @location(4) @interpolate(flat) surface: vec2<f32>,
  @location(5) world: vec3<f32>,
  @location(6) @interpolate(flat) id: u32,
}

fn unfold(e: vec2<f32>) -> vec3<f32> {
  var n = vec3<f32>(e, 1.0 - abs(e.x) - abs(e.y));
  let t = max(-n.z, 0.0);
  n.x += select(t, -t, n.x >= 0.0);
  n.y += select(t, -t, n.y >= 0.0);
  return normalize(n);
}

// The vertex in world: its grid position, origin plus u16s added in u32 and
// taken to f32 once, so a position two meshes reach by different origins
// has the same bits, through the instance's columns.
fn placed(v: Vertex) -> vec3<f32> {
  let g = vec3<f32>(v.grid.xyz + v.origin);
  return v.c0 * g.x + v.c1 * g.y + v.c2 * g.z + v.c3;
}

@vertex fn vs(v: Vertex) -> Corner {
  let p = placed(v);
  let cofactor = mat3x3<f32>(cross(v.c1, v.c2), cross(v.c2, v.c0),
    cross(v.c0, v.c1));
  let side = select(1.0, -1.0, dot(v.c0, cofactor[0]) < 0.0);
  let w = side * (cofactor * unfold(v.octahedral));
  let n = select(vec3<f32>(0.0), normalize(w), dot(w, w) > 0.0);
  return Corner(clip * vec4<f32>(p, 1.0), n, v.grid.w, v.tag.yz,
    v.paint.rgb, v.surface, p, v.tag.x);
}

// Whether world point p is on the side cut keeps.
fn kept(p: vec3<f32>) -> bool {
  return dot(cut.plane.xyz, p) + cut.plane.w >= 0.0;
}

// Whether the instance's flags are a marker's.
fn marker(bits: vec2<u32>) -> bool {
  return (bits.x & ${MARKER}u) != 0u;
}

fn selected(face: u32, bits: vec2<u32>) -> bool {
  if ((bits.x & 1u) != 0u) { return true; }
  if (bits.y == 0xFFFFFFFFu) { return false; }
  return ((words[bits.y + face / 32u] >> (face % 32u)) & 1u) != 0u;
}

fn mark(paint: vec3<f32>) -> vec3<f32> {
  let luminance = dot(paint, vec3<f32>(0.2126, 0.7152, 0.0722));
  let tint = select(vec3<f32>(0.6, 0.9, 1.0), vec3<f32>(0.05, 0.15, 0.6),
    luminance > 0.5);
  return mix(paint, tint, 0.6);
}

// The sRGB EOTF.
fn linear(c: vec3<f32>) -> vec3<f32> {
  return select(pow((c + 0.055) / 1.055, vec3<f32>(2.4)), c / 12.92,
    c <= vec3<f32>(0.04045));
}

// The sRGB OETF.
fn encoded(c: vec3<f32>) -> vec3<f32> {
  return select(1.055 * pow(c, vec3<f32>(1.0 / 2.4)) - 0.055, 12.92 * c,
    c <= vec3<f32>(0.0031308));
}

// Khronos PBR Neutral, as its reference code.
fn neutral(color: vec3<f32>) -> vec3<f32> {
  let start = 0.76;
  let desaturation = 0.15;
  let x = min(color.r, min(color.g, color.b));
  let offset = select(0.04, x - 6.25 * x * x, x < 0.08);
  let c = color - offset;
  let peak = max(c.r, max(c.g, c.b));
  if (peak < start) { return c; }
  let d = 1.0 - start;
  let top = 1.0 - d * d / (peak + d - start);
  let g = 1.0 - 1.0 / (desaturation * (peak - top) + 1.0);
  return mix(c * (top / peak), vec3<f32>(top), g);
}

// A softbox of half extents h centred on direction c, seen along d: tangent
// coordinates dot(d, t) / dot(d, c), t its tangents tx and ty across c, each
// edge softened over s.
fn softbox(d: vec3<f32>, c: vec3<f32>, tx: vec3<f32>, ty: vec3<f32>,
    h: vec2<f32>, s: f32) -> f32 {
  let facing = dot(d, c);
  if (facing <= 0.0) { return 0.0; }
  let x = abs(vec2<f32>(dot(d, tx), dot(d, ty))) / facing;
  let e = vec2<f32>(1.0) - smoothstep(h - s, h + s, x);
  return e.x * e.y;
}

fn keyward() -> vec3<f32> {
  return view.key[2].xyz;
}

// The studio's linear radiance along view direction d, its highlights
// softened by perceptual roughness: the sky and rim (sky) and the key's
// softbox, radiance 6 (glow).
fn env(d: vec3<f32>, rough: f32) -> vec3<f32> {
  return vec3<f32>(sky(d, rough) + 6.0 * glow(d, rough));
}

// The sky and the rim along d. The rim's tangents are horizontal and vertical
// across it.
fn sky(d: vec3<f32>, rough: f32) -> f32 {
  let rimward = normalize(vec3<f32>(0.8, 0.3, -0.5));
  let across = normalize(cross(vec3<f32>(0.0, 1.0, 0.0), rimward));
  let rim = softbox(d, rimward, across, cross(rimward, across),
    vec2<f32>(0.09, 0.7), 0.02 + 0.5 * rough);
  return mix(0.05, 0.6, smoothstep(-0.3, 0.6, d.y)) + 3.0 * rim;
}

// The share of the key's softbox seen along d.
fn glow(d: vec3<f32>, rough: f32) -> f32 {
  return softbox(d, keyward(), view.key[0].xyz, view.key[1].xyz,
    vec2<f32>(${KEY_BOX.join(", ")}), 0.02 + 0.5 * rough);
}

// The split-sum scale and bias of F0, Karis's analytic approximation.
fn split(rough: f32, nv: f32) -> vec2<f32> {
  let r = rough * vec4<f32>(-1.0, -0.0275, -0.572, 0.022) +
    vec4<f32>(1.0, 0.0425, 1.04, -0.04);
  let a004 = min(r.x * r.x, exp2(-9.28 * nv)) * r.x + r.y;
  return vec2<f32>(-1.04, 1.04) * a004 + r.zw;
}

// The key light, irradiance 3: Lambert, GGX D, height-correlated Smith V and
// Schlick F.
fn keyed(n: vec3<f32>, v: vec3<f32>, f0: vec3<f32>, diffuse: vec3<f32>,
    alpha: f32) -> vec3<f32> {
  let l = keyward();
  let nl = dot(n, l);
  if (nl <= 0.0) { return vec3<f32>(0.0); }
  let h = normalize(l + v);
  let nh = max(dot(n, h), 0.0);
  let nv = max(dot(n, v), 1e-4);
  let a2 = alpha * alpha;
  let q = nh * nh * (a2 - 1.0) + 1.0;
  let d = a2 / (PI * q * q);
  let vis = 0.5 / (nl * sqrt(nv * nv * (1.0 - a2) + a2) +
    nv * sqrt(nl * nl * (1.0 - a2) + a2));
  let f = f0 + (1.0 - f0) * pow(clamp(1.0 - dot(v, h), 0.0, 1.0), 5.0);
  return ((1.0 - f) * diffuse / PI + f * d * vis) * 3.0 * nl;
}

@fragment fn fs(c: Corner) -> @location(0) vec4<f32> {
  let flat = normalize(cross(dpdx(c.world), dpdy(c.world)));
  let whole = marker(c.bits);
  if (!whole && !kept(c.world)) { discard; }
  let toward = normalize(view.eye.xyz - c.world * view.eye.w);
  if (!whole && cut.paint.w != 0.0 &&
      dot(flat, c.n) * dot(flat, toward) < 0.0) {
    return vec4<f32>(cut.paint.rgb, 1.0);
  }
  let w = select(normalize(c.n), flat, dot(c.n, c.n) == 0.0);
  let frame = transpose(mat3x3<f32>(view.right.xyz, view.up.xyz,
    view.back.xyz));
  let v = frame * toward;
  let n = select(frame * w, -(frame * w), dot(frame * w, v) < 0.0);
  let paint = select(c.paint, mark(c.paint), selected(c.face, c.bits));
  let base = linear(paint);
  let metallic = c.surface.x;
  let rough = clamp(c.surface.y, 0.045, 1.0);
  let f0 = mix(vec3<f32>(0.04), base, metallic);
  let diffuse = base * (1.0 - metallic);
  let ab = split(rough, max(dot(n, v), 1e-4));
  let light = diffuse * sky(n, 1.0) +
    env(reflect(-v, n), rough) * (f0 * ab.x + ab.y) +
    keyed(n, v, f0, diffuse, rough * rough);
  return vec4<f32>(encoded(neutral(light)), 1.0);
}

@fragment fn hit(c: Corner) -> @location(0) vec4<u32> {
  if (!marker(c.bits) && !kept(c.world)) { discard; }
  return vec4<u32>(c.id, c.face, bitcast<u32>(c.at.z), 1u);
}

// The height above the plane along the key over T, the triangle's corners
// in map texel x, y and height share, and the point in world.
struct Cast {
  @builtin(position) @invariant at: vec4<f32>,
  @location(0) @interpolate(linear) height: f32,
  @location(1) @interpolate(flat) a: vec3<f32>,
  @location(2) @interpolate(flat) b: vec3<f32>,
  @location(3) @interpolate(flat) c: vec3<f32>,
  @location(4) world: vec3<f32>,
}

// An instance as caster reads it.
struct Instance {
  @location(1) c0: vec3<f32>,
  @location(2) c1: vec3<f32>,
  @location(3) c2: vec3<f32>,
  @location(4) c3: vec3<f32>,
  @location(9) origin: vec3<u32>,
}

// Vertex i of the mesh in world, as placed takes it there.
fn vertexAt(inst: Instance, i: u32) -> vec3<f32> {
  let w = 3u * i;
  let grid = vec3<u32>(verts[w] & 0xFFFFu, verts[w] >> 16u, verts[w + 1u] & 0xFFFFu);
  let g = vec3<f32>(grid + inst.origin);
  return inst.c0 * g.x + inst.c1 * g.y + inst.c2 * g.z + inst.c3;
}

fn onMap(q: vec4<f32>) -> vec3<f32> {
  return vec3<f32>(mapped(q.xy) * f32(SIDE), (plane(q.xy) - q.z) / light.reach.z);
}

// Vertex v of a non-indexed draw of the mesh's triangles: corner v % 3 of
// triangle v / 3, by light.clip.
@vertex fn caster(@builtin(vertex_index) v: u32, inst: Instance) -> Cast {
  let t = v - v % 3u;
  var q: array<vec4<f32>, 3>;
  var w: array<vec3<f32>, 3>;
  for (var k = 0u; k < 3u; k++) {
    let i = t + k;
    w[k] = vertexAt(inst, (tris[i / 2u] >> (16u * (i & 1u))) & 0xFFFFu);
    q[k] = light.clip * vec4<f32>(w[k], 1.0);
  }
  let p = q[v % 3u];
  return Cast(p, (plane(p.xy) - p.z) / light.reach.z, onMap(q[0]), onMap(q[1]),
    onMap(q[2]), w[v % 3u]);
}

// Level l of marks, after every level below it: its first texel, then its
// side.
fn level(l: u32) -> vec2<u32> {
  let side = SIDE >> l;
  return vec2<u32>((4u * SIDE * SIDE - 4u * side * side) / 3u, side);
}

// The slice of height share h, 10 an octave: penumbra width grows with
// height; at 8 an octave V is up to 0.089 off traced rays, at 10 0.076.
fn slice(h: f32) -> u32 {
  return u32(clamp(floor(64.0 + 10.0 * log2(max(h, 1e-30))), 0.0, 63.0));
}

// The bits of slices a to b in a texel's two u32s of marks, slice k bit k % 32
// of word k / 32; none when b < a.
fn span(a: u32, b: u32) -> vec2<u32> {
  let base = vec2<u32>(0u, 32u);
  let s = max(vec2<u32>(a), base);
  let e = min(vec2<u32>(b), base + 31u);
  let m = (vec2<u32>(0xFFFFFFFFu) >> (31u - (max(e, s) - s))) << (s - base);
  return select(vec2<u32>(0u), m, s <= e);
}

fn cross2(a: vec2<f32>, b: vec2<f32>) -> f32 {
  return a.x * b.y - a.y * b.x;
}

// The least and most height share triangle a, b, c (map texel x, y and
// share) reaches in the texel from lo to lo + 1, whose centre, at share h,
// it covers. A linear function's extremes over the triangle cut to the texel
// lie at the cut's corners: the triangle's corners in the texel, the points
// where its edges cross the texel's sides and the texel's corners in it, each
// a mix of a, b and c, so the result stays within their shares however thin
// the triangle.
fn reached(a: vec3<f32>, b: vec3<f32>, c: vec3<f32>, lo: vec2<f32>, h: f32) -> vec2<f32> {
  var r = vec2<f32>(h);
  let hi = lo + 1.0;
  var v = array<vec3<f32>, 3>(a, b, c);
  for (var i = 0u; i < 3u; i++) {
    let p = v[i];
    let q = v[(i + 1u) % 3u];
    if (all(p.xy >= lo) && all(p.xy <= hi)) { r = vec2<f32>(min(r.x, p.z), max(r.y, p.z)); }
    for (var k = 0u; k < 4u; k++) {
      let j = k & 1u;
      let side = select(lo[j], hi[j], k >= 2u);
      let e = q[j] - p[j];
      if (e != 0.0) {
        let u = (side - p[j]) / e;
        let m = mix(p, q, clamp(u, 0.0, 1.0));
        let o = 1u - j;
        if (u >= 0.0 && u <= 1.0 && m[o] >= lo[o] && m[o] <= hi[o]) {
          r = vec2<f32>(min(r.x, m.z), max(r.y, m.z));
        }
      }
    }
  }
  let area = cross2(b.xy - a.xy, c.xy - a.xy);
  if (area != 0.0) {
    for (var k = 0u; k < 4u; k++) {
      let x = lo + vec2<f32>(f32(k & 1u), f32(k >> 1u));
      let wa = cross2(b.xy - x, c.xy - x) / area;
      let wb = cross2(c.xy - x, a.xy - x) / area;
      let wc = 1.0 - wa - wb;
      if (wa >= 0.0 && wb >= 0.0 && wc >= 0.0) {
        let s = clamp(wa * a.z + wb * b.z + wc * c.z, min(min(a.z, b.z), c.z),
          max(max(a.z, b.z), c.z));
        r = vec2<f32>(min(r.x, s), max(r.y, s));
      }
    }
  }
  return r;
}

// A fragment marks the slices of the heights its triangle reaches in its
// texel, so a steep face leaves no gap between texel centres, and a mark
// lies within a texel and a slice of a point of the triangle. A fragment
// whose point the section cuts away marks nothing, as fs discards it, so only
// the side kept casts; a texel the plane crosses marks its triangle's
// heights there when its centre's point is kept.
@fragment fn stamp(f: Cast) {
  if (f.height > 0.0 && kept(f.world)) {
    let p = vec2<u32>(f.at.xy);
    let band = reached(f.a, f.b, f.c, floor(f.at.xy), f.height);
    let m = span(slice(band.x), slice(band.y));
    let i = 2u * (p.y * SIDE + p.x);
    for (var w = 0u; w < 2u; w++) {
      if (m[w] != 0u) { atomicOr(&marks[i + w], m[w]); }
    }
  }
}

struct Floor {
  @builtin(position) at: vec4<f32>,
  @location(0) seen: vec3<f32>, // light-space x, y and z
}

// The catcher at depth 0.5, where the pipeline's compare always passes.
@vertex fn ground(@builtin(vertex_index) k: u32) -> Floor {
  var order = array<u32, 6>(0u, 1u, 2u, 0u, 2u, 3u);
  let p = light.corners[order[k]];
  let c = clip * p;
  return Floor(vec4<f32>(c.xy, 0.5 * c.w, c.w), (light.clip * p).xyz);
}

// Light-space x, y, the map's clip space, as a texture coordinate.
fn mapped(q: vec2<f32>) -> vec2<f32> {
  return vec2<f32>(0.5 + 0.5 * q.x, 0.5 - 0.5 * q.y);
}

fn plane(q: vec2<f32>) -> f32 {
  return dot(light.ground.xy, q) + light.ground.z;
}

// Level halved's texel: the OR of its 2x2 texels a level below.
@compute @workgroup_size(8, 8) fn halve(@builtin(global_invocation_id) g: vec3<u32>) {
  let dst = level(halved);
  let src = level(halved - 1u);
  if (g.x >= dst.y || g.y >= dst.y) { return; }
  for (var w = 0u; w < 2u; w++) {
    var m = 0u;
    for (var k = 0u; k < 4u; k++) {
      let c = 2u * g.xy + vec2<u32>(k & 1u, k >> 1u);
      m |= tree[2u * (src.x + c.y * src.y + c.x) + w];
    }
    tree[2u * (dst.x + g.y * dst.y + g.x) + w] = m;
  }
}

// 1 when the ray from map texel coordinate at, going dir texels as its height
// share t goes 0 to 1, crosses a marked slice, else 0. The ray is a machine
// over its level and t, starting at, and never rising past, the level whose
// cell is a quarter to a half of its run. Clear: t is 1 or past the map's edge.
// Advance: the cell's slices t to its exit are empty, so t moves to the exit,
// a level up only when the ray leaves the parent cell too. Descend: the cell
// is marked above level 0. Blocked: it is marked at level 0. t is f32, so a
// ray that fails to advance would hang the frame: it is blocked after 400
// steps, where the scenes' rays end within 48.
fn traced(at: vec2<f32>, dir: vec2<f32>) -> f32 {
  let safe = select(dir, vec2<f32>(1e-20), abs(dir) < vec2<f32>(1e-20));
  let inv = 1.0 / safe;
  let a = (vec2<f32>(0.0) - at) * inv;
  let b = (vec2<f32>(f32(SIDE)) - at) * inv;
  var t = max(max(min(a.x, b.x), min(a.y, b.y)), 0.0);
  let end = min(min(max(a.x, b.x), max(a.y, b.y)), 1.0);
  let ahead = step(vec2<f32>(0.0), safe);
  // A cell is looked up a little ahead of t, so a ray at its exit finds the
  // next cell.
  let nudge = (2.0 * ahead - 1.0) * NUDGE;
  let cap = u32(clamp(ceil(log2(max(max(abs(dir.x), abs(dir.y)), 1.0))) - 2.0, 0.0,
    f32(TOP)));
  var lvl = cap;
  var lo = slice(t);
  for (var n = 0u; n < 400u; n++) {
    if (t >= end) { return 0.0; }
    let size = f32(1u << lvl);
    let l = level(lvl);
    let cell = clamp(floor((at + safe * t + nudge) / size), vec2<f32>(0.0),
      vec2<f32>(f32(l.y) - 1.0));
    let far = ((cell + ahead) * size - at) * inv;
    let leave = min(max(min(far.x, far.y), t + 1e-6), end);
    let hi = slice(leave);
    let g = grid[l.x + u32(cell.y) * l.y + u32(cell.x)];
    if (all((g & span(lo, hi)) == vec2<u32>(0u))) {
      t = leave;
      lo = hi;
      // It leaves the parent cell when it leaves an odd cell forward or an
      // even one back across the axis it exits by.
      let across = far.x < far.y;
      let odd = (u32(select(cell.y, cell.x, across)) & 1u) == 1u;
      if (odd == (select(ahead.y, ahead.x, across) > 0.5)) { lvl = min(lvl + 1u, cap); }
    } else if (lvl == 0u) {
      return 1.0;
    } else {
      lvl--;
    }
  }
  return 1.0;
}

// The ray from a ground point toward c, -1 to 1 across the softbox, in map
// texels per unit of height share: it rises 1 + slope.c times as fast as the
// key's.
fn toward(c: vec2<f32>) -> vec2<f32> {
  let reach = 0.5 * f32(SIDE) * light.reach.z * light.reach.xy;
  let slope = light.ground.xy * light.reach.xy;
  return reach * c * vec2<f32>(1.0, -1.0) / (1.0 + dot(slope, c));
}

// Ray m of a pixel's 16, turned by o: toward the point (m, 3 m mod 16) / 16
// + o of the softbox, 0 to 1 across it, taken mod 1.
fn ray(m: u32, o: vec2<f32>) -> vec2<f32> {
  let u = fract(vec2<f32>(vec2<u32>(m, (3u * m) % 16u)) / 16.0 + o);
  return toward(2.0 * u - 1.0);
}

// The k of shade's pixel px, 0 to 15, fixed by px mod 4: 4 b(x mod 2, y mod
// 2) + b(x / 2 mod 2, y / 2 mod 2), b(0, 0) = 0, b(1, 1) = 1, b(1, 0) = 2,
// b(0, 1) = 3, the 4x4 Bayer order.
fn order(px: vec2<f32>) -> u32 {
  let p = vec2<u32>(px);
  let low = p & vec2<u32>(1u);
  let high = (p >> vec2<u32>(1u)) & vec2<u32>(1u);
  return 4u * (2u * (low.x ^ low.y) + low.y) + 2u * (high.x ^ high.y) + high.y;
}

// The x mod 4, y mod 4 of the shade pixels whose k is k: order's inverse.
fn place(k: u32) -> vec2<f32> {
  let b = vec2<u32>(k >> 2u, k & 3u);
  let y = b & vec2<u32>(1u);
  let x = (b >> vec2<u32>(1u)) ^ y;
  return vec2<f32>(f32(x.x + 2u * x.y), f32(y.x + 2u * y.y));
}

// The turn of the shade pixels whose k is k, their rays' offset over the
// softbox: k (1, 19) / 256, which, k in order's Bayer order, puts any 4x4
// block's rays on the lattice (j, 19 j mod 256) / 256 and an even 2x2
// block's on one of its 64-point lattices, so near pixels' rays lie apart and
// fill the softbox together; plus s_k (14, 10) / 256 + t_k (-13, 9) / 256,
// (s_k, t_k) = 0.5 + k (0.7549, 0.5698) mod 1, a place of its own in the
// lattice's cell, which (14, 10) / 256 and (-13, 9) / 256 span. So a 4x4
// block's 256 rays lie one in each cell, and the shift breaks up the
// lattice's lines, along which many rays' shadows would coincide as a band,
// an offset copy of an outline; shadow's 4x4 box takes all 256. The turn is
// fixed per k, so a ray's shadow moves only with the ground point and two
// draws of a view give the same pixels.
fn turned(k: u32) -> vec2<f32> {
  let x = f32(k);
  let s = fract(0.5 + x * vec2<f32>(0.7548777, 0.5698403));
  return (x * vec2<f32>(1.0, 19.0) + s.x * vec2<f32>(14.0, 10.0) +
    s.y * vec2<f32>(-13.0, 9.0)) / 256.0;
}

// Bit m set when ray m, turned by turned(order(px)), from the ground point q,
// light x and y, traces clear, for shade's pixel px.
fn clearing(q: vec2<f32>, px: vec2<f32>) -> u32 {
  let at = mapped(q) * f32(SIDE);
  let o = turned(order(px));
  var bits = 0u;
  for (var m = 0u; m < 16u; m++) {
    if (traced(at, ray(m, o)) == 0.0) { bits |= 1u << m; }
  }
  return bits;
}

struct Seen {
  @location(0) v: vec4<f32>,
  @location(1) bits: vec4<u32>,
}

@fragment fn seen(f: Floor) -> Seen {
  let bits = clearing(f.seen.xy, floor(f.at.xy));
  return Seen(vec4<f32>(f32(countOneBits(bits)) / 16.0, 0.0, 0.0, 1.0),
    vec4<u32>(bits, 0u, 0u, 0u));
}

@fragment fn shadow(f: Floor) -> @location(0) vec4<f32> {
  // V's mean over the 4x4 box of shade's pixels centred on the fragment, or
  // the nearest inside shade, so each turn weighs alike (a shade under 4
  // pixels a side repeats its edge pixels): along each axis pixels n to n + 4
  // weigh 1 - e, 1, 1, 1 and e over 4, taken by three linear taps, n + e
  // being the box's lowest edge in shade's pixels.
  let size = vec2<f32>(textureDimensions(shade));
  let a = max(min(0.5 * f.at.xy - 2.0, size - 4.0), vec2<f32>(0.0));
  let n = floor(a);
  let e = a - n;
  var w = array<vec2<f32>, 3>(2.0 - e, vec2<f32>(1.0), 1.0 + e);
  var p = array<vec2<f32>, 3>(n + 0.5 + 1.0 / (2.0 - e), n + 2.5, n + 3.5 + e / (1.0 + e));
  var v = 0.0;
  for (var i = 0u; i < 3u; i++) {
    for (var j = 0u; j < 3u; j++) {
      v += w[i].x * w[j].y * textureSampleLevel(shade, filtered,
        vec2<f32>(p[i].x, p[j].y) / size, 0.0).x;
    }
  }
  v /= 16.0;
  let up = vec3<f32>(0.0, 1.0, 0.0);
  let ambient = sky(up, 1.0);
  let key = 3.0 * keyward().y / PI;
  return vec4<f32>(encoded(vec3<f32>((ambient + key * v) / (ambient + key))),
    1.0);
}

// The lowest height share of slice k.
fn bottom(k: u32) -> f32 {
  return select(exp2((f32(k) - 64.0) / 10.0), 0.0, k == 0u);
}

// The height share of light-space point q.
fn share(q: vec4<f32>) -> f32 {
  return (plane(q.xy) - q.z) / light.reach.z;
}

// Ray r's footprint of a box, the ground whose ray r can cross it, in the
// quarter target's pixels: the ground's world point; the box grown by a map
// texel and traced's nudge in light x and y and a slice in height share, as
// the world's axes take them, so every ray a mark of a triangle in the box
// blocks crosses it: the mark lies in the ray's texel and slice; the world
// steps of a map texel in light x and in y at a fixed height share, and of a
// unit of height share at a fixed light x, y; and r, 16 k + m for ray m of
// turn k.
struct Reach {
  @builtin(position) at: vec4<f32>,
  @location(0) world: vec3<f32>,
  @location(1) @interpolate(flat) lo: vec3<f32>,
  @location(2) @interpolate(flat) hi: vec3<f32>,
  @location(3) @interpolate(flat) wx: vec3<f32>,
  @location(4) @interpolate(flat) wy: vec3<f32>,
  @location(5) @interpolate(flat) wh: vec3<f32>,
  @location(6) @interpolate(flat) r: u32,
}

// Vertex v % 6 of ray r = v / 6's footprint: the light-space rectangle of
// the grown box's corners in map texels, widened the other way by how far
// the ray goes between its lowest and highest height shares, each 0 or more,
// cut to the catcher's, and laid on the catcher's plane: light x, y is affine
// along it, so the catcher's corners place it. Then into the quarter target:
// clip x and y moved so that its pixel q's centre lies where shade pixel
// 4 q + place(r / 16)'s did, an affine map of the screen that keeps w, so the
// interpolated world point at each pixel is the one shade's pixel had. A
// box's 256 rays so cover about 16 A_r fragments, A_r a ray's footprint in
// view in shade's pixels, at one cross test each at most, where one footprint
// over every ray would cover its union, (1 + S / b)^2 A_r for a penumbra of S
// over a box of b pixels, at up to 16 tests each; for that a box runs this
// vertex 6 * 256 times, each doing the box's work again, which outweighs its
// fragments for a box of few pixels. A box whose eight corners the section
// all cuts away has no footprint: every vertex lies outside clip space, as
// stamp marks nothing of it.
@vertex fn footprint(@builtin(vertex_index) v: u32, @location(0) lo: vec3<f32>,
    @location(1) hi: vec3<f32>) -> Reach {
  let k = v % 6u;
  let r = v / 6u;
  if (cutAway(lo, hi)) {
    return Reach(vec4<f32>(2.0, 2.0, 2.0, 1.0), vec3<f32>(0.0), lo, hi,
      vec3<f32>(0.0), vec3<f32>(0.0), vec3<f32>(0.0), r);
  }
  let m = mat3x3<f32>(light.clip[0].xyz, light.clip[1].xyz, light.clip[2].xyz);
  let inv = transpose(mat3x3<f32>(cross(m[1], m[2]), cross(m[2], m[0]),
    cross(m[0], m[1]))) * (1.0 / dot(m[0], cross(m[1], m[2])));
  let texel = 2.0 / f32(SIDE);
  let wx = inv * vec3<f32>(texel, 0.0, light.ground.x * texel);
  let wy = inv * vec3<f32>(0.0, -texel, -light.ground.y * texel);
  let wh = inv * vec3<f32>(0.0, 0.0, -light.reach.z);
  var top = -3e38;
  for (var c = 0u; c < 8u; c++) {
    let high = vec3<bool>((c & 1u) != 0u, (c & 2u) != 0u, (c & 4u) != 0u);
    top = max(top, share(light.clip * vec4<f32>(select(lo, hi, high), 1.0)));
  }
  let s = slice(top);
  let grow = (1.0 + NUDGE) * (abs(wx) + abs(wy)) +
    max(bottom(s + 1u) - bottom(s), bottom(1u)) * abs(wh);
  let a = lo - grow;
  let b = hi + grow;
  var r0 = vec2<f32>(3e38);
  var r1 = vec2<f32>(-3e38);
  top = -3e38;
  var low = 3e38;
  for (var c = 0u; c < 8u; c++) {
    let high = vec3<bool>((c & 1u) != 0u, (c & 2u) != 0u, (c & 4u) != 0u);
    let q = light.clip * vec4<f32>(select(a, b, high), 1.0);
    r0 = min(r0, mapped(q.xy) * f32(SIDE));
    r1 = max(r1, mapped(q.xy) * f32(SIDE));
    top = max(top, share(q));
    low = min(low, share(q));
  }
  let d = ray(r % 16u, turned(r / 16u));
  let most = max(d * max(top, 0.0), d * max(low, 0.0));
  let least = min(d * max(top, 0.0), d * max(low, 0.0));
  let e0 = mapped((light.clip * light.corners[0]).xy) * f32(SIDE);
  let e2 = mapped((light.clip * light.corners[2]).xy) * f32(SIDE);
  let f0 = max(r0 - most, min(e0, e2));
  let f1 = max(min(r1 - least, max(e0, e2)), f0);
  var quad = array<vec2<f32>, 6>(vec2<f32>(0.0, 0.0), vec2<f32>(1.0, 0.0),
    vec2<f32>(1.0, 1.0), vec2<f32>(0.0, 0.0), vec2<f32>(1.0, 1.0), vec2<f32>(0.0, 1.0));
  let u = (mix(f0, f1, quad[k]) - e0) / (e2 - e0);
  let p = light.corners[0] + u.x * (light.corners[1] - light.corners[0]) +
    u.y * (light.corners[3] - light.corners[0]);
  let c = clip * p;
  let size = vec2<f32>(textureDimensions(clears));
  let o = (1.5 - place(r / 16u)) / (2.0 * size);
  let x = 0.25 * (c.x + c.w) + c.w * (o.x - 1.0);
  let y = c.w * (1.0 - o.y) - 0.25 * (c.w - c.y);
  return Reach(vec4<f32>(x, y, 0.5 * c.w, c.w), p.xyz, a, b, wx, wy, wh, r);
}

// Whether the ray from world point p, going d a unit of height share, crosses
// the box lo to hi at a height share of 0 or more, past T too, where traced
// finds it clear: an occlude box can reach above the casters' box.
fn crosses(p: vec3<f32>, d: vec3<f32>, lo: vec3<f32>, hi: vec3<f32>) -> bool {
  let safe = select(d, vec3<f32>(1e-30), abs(d) < vec3<f32>(1e-30));
  let a = (lo - p) / safe;
  let b = (hi - p) / safe;
  let t0 = max(max(max(min(a.x, b.x), min(a.y, b.y)), min(a.z, b.z)), 0.0);
  let t1 = min(min(max(a.x, b.x), max(a.y, b.y)), max(a.z, b.z));
  return t0 <= t1;
}

// Passes at the quarter target's pixel when its shade pixel, inside shade,
// has ray f.r's bit in clears set and that ray crosses the box.
@fragment fn crossed(f: Reach) {
  let px = 4.0 * floor(f.at.xy) + place(f.r / 16u);
  if (any(px >= vec2<f32>(textureDimensions(clears)))) { discard; }
  let bits = textureLoad(clears, vec2<i32>(px), 0).x;
  let d = ray(f.r % 16u, turned(f.r / 16u));
  if (((bits >> (f.r % 16u)) & 1u) == 1u &&
      crosses(f.world, d.x * f.wx + d.y * f.wy + f.wh, f.lo, f.hi)) { return; }
  discard;
}

// Corner c of the box lo to hi in world.
fn worldCorner(c: u32, lo: vec3<f32>, hi: vec3<f32>) -> vec3<f32> {
  let high = vec3<bool>((c & 1u) != 0u, (c & 2u) != 0u, (c & 4u) != 0u);
  return select(lo, hi, high);
}

// Whether the section cuts away all eight corners of the box lo to hi.
fn cutAway(lo: vec3<f32>, hi: vec3<f32>) -> bool {
  for (var c = 0u; c < 8u; c++) {
    if (kept(worldCorner(c, lo, hi))) { return false; }
  }
  return true;
}

fn corner(c: u32, lo: vec3<f32>, hi: vec3<f32>) -> vec4<f32> {
  return clip * vec4<f32>(worldCorner(c, lo, hi), 1.0);
}

@vertex fn box(@builtin(vertex_index) k: u32, @location(0) lo: vec3<f32>,
    @location(1) hi: vec3<f32>) -> @builtin(position) vec4<f32> {
  if (cutAway(lo, hi)) { return vec4<f32>(2.0, 2.0, 2.0, 1.0); }
  var near = 0u;
  for (var c = 0u; c < 8u; c++) {
    if (corner(c, lo, hi).z < 0.0) { near++; }
  }
  if (near != 0u && near != 8u) {
    var quad = array<vec2<f32>, 6>(vec2<f32>(-1.0, -1.0), vec2<f32>(1.0, -1.0),
      vec2<f32>(1.0, 1.0), vec2<f32>(-1.0, -1.0), vec2<f32>(1.0, 1.0),
      vec2<f32>(-1.0, 1.0));
    return vec4<f32>(select(vec2<f32>(0.0), quad[min(k, 5u)], k < 6u), 0.0, 1.0);
  }
  var corners = array<u32, 36>(0u, 2u, 6u, 0u, 6u, 4u, 1u, 3u, 7u, 1u, 7u, 5u,
    0u, 1u, 5u, 0u, 5u, 4u, 2u, 3u, 7u, 2u, 7u, 6u,
    0u, 1u, 3u, 0u, 3u, 2u, 4u, 5u, 7u, 4u, 7u, 6u);
  return corner(corners[k], lo, hi);
}
`;

// A pick that finds no instance; 0x3F800000 is 1.0's bits.
const NONE = [-1, 0, 0x3F800000];

const INSTANCE = 72; // bytes in an instance
const PLACED = INSTANCE + 12; // an instance with its mesh's origin, as grouped writes it
const CAST_ONLY = 2; // an instance's flags bit 1: it casts and is not drawn
const QUERIES = 4096; // WebGPU's most queries in one query set

// The rows of the inverse of m, a column-major 4x4, in binary64 by
// Gauss-Jordan elimination with partial pivoting; null when m is singular.
function inverse(m) {
  const a = [0, 1, 2, 3].map((r) => [0, 1, 2, 3].map((c) => m[4 * c + r])
    .concat([0, 1, 2, 3].map((c) => (c === r ? 1 : 0))));
  for (let c = 0; c < 4; c++) {
    let p = c;
    for (let r = c + 1; r < 4; r++)
      if (Math.abs(a[r][c]) > Math.abs(a[p][c])) p = r;
    if (a[p][c] === 0) return null;
    [a[c], a[p]] = [a[p], a[c]];
    const pivot = a[c][c];
    for (let j = 0; j < 8; j++) a[c][j] /= pivot;
    for (let r = 0; r < 4; r++) {
      const f = a[r][c];
      if (r !== c) for (let j = 0; j < 8; j++) a[r][j] -= f * a[c][j];
    }
  }
  return a.map((row) => row.slice(4));
}

const dot3 = (a, b) => a[0] * b[0] + a[1] * b[1] + a[2] * b[2];
const unit = (a) => { const l = Math.hypot(...a); return a.map((v) => v / l); };

// SHADER's view of clip matrix m, column-major: eye, right, up and back, 16
// numbers in binary64, or null when m is singular or the view comes out not finite. eye is
// m⁻¹ (0, 0, 1, 0), the centre of projection (E, 1), or the direction (d, 0)
// when its w is 0, as an affine m's is exactly, negated if need be so that
// the way toward it lowers NDC depth; back is V at the unprojected NDC
// centre, right the unprojected (1, 0, 0.5) less that centre, orthogonal to
// back, and up the unprojected (0, 1, 0.5) less that centre, orthogonal to
// back and right: no cross product, whose sign would follow the world's
// handedness.
function viewer(m) {
  const inv = inverse(m);
  if (!inv) return null;
  const apply = (p) => inv.map((row) => row.reduce((s, v, k) => s + v * p[k], 0));
  const unproject = (x, y, z) => {
    const [a, b, c, w] = apply([x, y, z, 1]);
    return [a / w, b / w, c / w];
  };
  const minus = (a, b) => a.map((v, k) => v - b[k]);
  const h = apply([0, 0, 1, 0]);
  const length = Math.hypot(h[0], h[1], h[2]);
  let eye = h[3] !== 0
    ? [h[0] / h[3], h[1] / h[3], h[2] / h[3], 1]
    : [h[0] / length, h[1] / length, h[2] / length, 0];
  const centre = unproject(0, 0, 0.5);
  const toward = () => minus(eye.slice(0, 3), centre.map((v) => v * eye[3]));
  if (dot3(toward(), minus(unproject(0, 0, 0.25), unproject(0, 0, 0.75))) < 0)
    eye = eye.map((v) => -v);
  const back = unit(toward());
  const along = (a, b) => b.map((v) => v * dot3(a, b));
  const across = minus(unproject(1, 0, 0.5), centre);
  const right = unit(minus(across, along(across, back)));
  const above = minus(unproject(0, 1, 0.5), centre);
  const up = unit(minus(minus(above, along(above, back)), along(above, right)));
  const view = [...eye, ...right, 0, ...up, 0, ...back, 0];
  return view.every(Number.isFinite) ? view : null;
}

const cross3 = (a, b) => [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2],
  a[0] * b[1] - a[1] * b[0]];
const scaled = (a, k) => a.map((v) => v * k);
const plus = (...vs) => [0, 1, 2].map((k) => vs.reduce((s, v) => s + v[k], 0));

// The light event's numbers (turn.js), in the view's own coordinates: the
// key softbox's tangents, horizontal and vertical across KEY, its direction,
// KEY_BOX and the map's side. Laid on the view's axes they are the key's
// axes env, keyed and the shadow all use (keyAxes).
export const LIGHT = (() => {
  const c = unit(KEY);
  const across = unit(cross3([0, 1, 0], c));
  return Float32Array.of(...across, ...cross3(c, across), ...c, ...KEY_BOX,
    SHADOW_SIDE);
})();

// The key light's world axes for viewer's view: x and y the key softbox's
// tangents, z toward the key, LIGHT's laid on the view's right, up and back.
function keyAxes(axes) {
  const [right, up, back] = [4, 8, 12].map((k) => axes.slice(k, k + 3));
  const world = (k) => plus(scaled(right, LIGHT[k]), scaled(up, LIGHT[k + 1]),
    scaled(back, LIGHT[k + 2]));
  return { x: world(0), y: world(3), z: world(6) };
}

// The View uniform, 28 f32s: viewer's eye, the studio's right, up and back,
// then the key's world axes in the studio's right, up and back.
function viewed(axes, key) {
  const [right, up, back] = [4, 8, 12].map((k) => axes.slice(k, k + 3));
  const studio = (w) => [dot3(w, right), dot3(w, up), dot3(w, back), 0];
  return Float32Array.of(...axes, ...studio(key.x), ...studio(key.y), ...studio(key.z));
}

// The Light uniform, 40 f32s, for a ground record of 21 (turn.js) and the
// key's axes the record was fitted for. The map's x and y
// cover M, so its texel is M's larger side over SHADOW_SIDE; its depth runs
// over the casters' key z, from the nearest, 0, to the farthest, 1, 1% to
// spare at each end, so clipping keeps a caster at either end. reach.z is T in
// units of depth. The catcher is C laid on the plane: past it the catcher
// would draw only the clear's white. An axis in which M has no extent takes a
// spare of a millionth of its largest extent or the casters' depth, so the fit
// keeps the scene's own scale whatever its units.
function lit(fit, a) {
  const n = Array.from(fit.subarray(0, 3)), d = fit[3];
  const [lo, hi] = [[fit[10], fit[12]], [fit[11], fit[13]]];
  const [x0, x1, y0, y1] = fit.subarray(14, 18);
  const [tall, near, far] = fit.subarray(18, 21);
  const nx = dot3(n, a.x), ny = dot3(n, a.y), nz = dot3(n, a.z);
  const spare = Math.max(hi[0] - lo[0], hi[1] - lo[1], near - far) * 1e-6;
  const [cx, cy] = [(lo[0] + hi[0]) / 2, (lo[1] + hi[1]) / 2];
  const ex = Math.max((hi[0] - lo[0]) / 2, spare);
  const ey = Math.max((hi[1] - lo[1]) / 2, spare);
  const pad = Math.max(near - far, spare) / 100;
  const top = near + pad;
  const span = near - far + 2 * pad;
  // The clip matrix's rows: x, y, depth and w.
  const rows = [[...scaled(a.x, 1 / ex), -cx / ex], [...scaled(a.y, 1 / ey), -cy / ey],
    [...scaled(a.z, -1 / span), top / span], [0, 0, 0, 1]];
  const D = tall / nz;
  const corner = (x, y) => [...plus(scaled(a.x, x), scaled(a.y, y),
    scaled(a.z, -(d + x * nx + y * ny) / nz)), 1];
  const out = new Float32Array(40);
  for (let c = 0; c < 4; c++) for (let r = 0; r < 4; r++) out[4 * c + r] = rows[r][c];
  out.set([...corner(x0, y0), ...corner(x1, y0), ...corner(x1, y1),
    ...corner(x0, y1)], 16);
  out.set([ex * nx / (nz * span), ey * ny / (nz * span),
    (top + (d + cx * nx + cy * ny) / nz) / span, 0], 32);
  out.set([span * LIGHT[9] / ex, span * LIGHT[10] / ey, D / span, 0], 36);
  return out;
}

// The waits between requestAdapter's tries, in ms: 1.5 s in all.
const RETRIES = [100, 200, 400, 800];

// WebGPU's adapter, or null. Headless GPU Chromium has answered null within
// about a second of its start, so a null is asked again after each of
// RETRIES' waits before it stands. The signal's abort ends a wait and rejects.
async function adapterOf(signal) {
  let adapter = await navigator.gpu.requestAdapter();
  for (const ms of RETRIES) {
    if (adapter) break;
    signal.throwIfAborted();
    await new Promise((resolve, reject) => {
      const stop = () => {
        clearTimeout(timer);
        reject(signal.reason);
      };
      const timer = setTimeout(() => {
        signal.removeEventListener("abort", stop);
        resolve();
      }, ms);
      signal.addEventListener("abort", stop, { once: true });
    });
    adapter = await navigator.gpu.requestAdapter();
  }
  return adapter;
}

// WebGPU on the canvas: setup's renderer, whose release destroys the device
// and everything allocated from it. A canvas holding another context is
// rejected before a device exists; a later setup failure releases the device.
// The mount's signal ends the adapter's retries. screened(n) hears that draw n
// is on screen.
async function gpu(canvas, fail, signal, screened) {
  if (!navigator.gpu) throw new Error("this browser has no WebGPU");
  const context = canvas.getContext("webgpu");
  if (!context) throw new Error("the canvas already has a context other than WebGPU");
  const adapter = await adapterOf(signal);
  if (!adapter) throw new Error("WebGPU found no adapter");
  const device = await adapter.requestDevice();
  const release = () => {
    context.unconfigure();
    device.destroy();
  };
  try {
    return setup(canvas, context, device, release, fail, screened);
  } catch (e) {
    release();
    throw e;
  }
}

// The instances regrouped, the drawn instances (flags bits 1 and 2 clear), the
// cast-only instances (bit 1) and the markers (bit 2), each by handle, each
// handle in the order it first appears, each instance followed by
// origin(handle)'s three u32s in PLACED bytes; and the [handle, first, count]
// runs over each of the three.
// An instance whose origin(handle) is null, a failed mesh's, is left out.
function grouped(instances, count, origin) {
  const v = new DataView(instances.buffer, instances.byteOffset, instances.byteLength);
  const groups = [new Map(), new Map(), new Map()];
  for (let i = 0; i < count; i++) {
    const handle = v.getUint32(i * INSTANCE + 48, true);
    if (origin(handle) === null) continue;
    const flags = v.getUint32(i * INSTANCE + 56, true);
    const group = groups[flags & CAST_ONLY ? 1 : flags & MARKER ? 2 : 0];
    if (!group.has(handle)) group.set(handle, []);
    group.get(handle).push(i);
  }
  const ordered = new Uint8Array(count * PLACED);
  const out = new DataView(ordered.buffer);
  let at = 0;
  const [runs, casts, markers] = groups.map((group) => {
    const list = [];
    for (const [handle, indices] of group) {
      list.push([handle, at, indices.length]);
      const o = origin(handle);
      for (const i of indices) {
        ordered.set(instances.subarray(i * INSTANCE, (i + 1) * INSTANCE), PLACED * at);
        o.forEach((v, k) => out.setUint32(PLACED * at + INSTANCE + 4 * k, v, true));
        at++;
      }
    }
    return list;
  });
  return [ordered, runs, casts, markers];
}

// The renderer holds each mesh by handle as a vertex buffer of its 12-byte
// vertices and an index buffer of its u16 triangles, and its origin. draw
// takes its instances, matrix, view, section, light and highlight words as its
// record is read; a submitted draw, and a pick's probe of a held draw, write
// the instances, each with its mesh's origin, to an instance buffer; a submitted
// draw writes its words to a storage buffer, and
// issues one indexed, instanced draw per handle. Each buffer is padded to
// the 4 bytes WebGPU's sizes and writes need, and the instance and
// highlight buffers grow when a write needs more. A draw samples 4 times
// per pixel: into a 4x colour texture resolved into the canvas's, then
// discarded, against a 4x depth texture, both of the drawing buffer's size,
// which a submitted draw makes again when that size has changed. The depth
// texture keeps the last draw submitted's depth, the matrix buffer its matrix
// and the view buffer its view: the last view viewer gave, the identity
// matrix's before any, with the right, up and back of the ground held then,
// and the key's axes laid on that view, in those (viewed).
// While a ground is held, marks exist with area, the caster pass's attachment
// SHADOW_SIDE square, and with shade and clears, half the drawing buffer's
// size rounded up, which a submitted draw that shades makes again when that
// size has changed. section keeps a section record's plane and colour as
// cut's eight f32s, which each submitted draw, and a pick's probe of a held
// draw, write to the cut buffer, so its shadow, and a pick or occlude, reads
// the last draw's section. Each
// submitted draw that shades writes light and shadeMatrix, so these stay the
// last such draw's until the next, and occlude after a resize answers the
// last draw. clears is
// made, and cleared outside the catcher, with every ray clear (ALL_CLEAR), as
// V is 1 there and marks are made empty. A draw while a ground of 21 is held
// first draws every instance but the markers into marks along the key, ORs the
// marks into their levels, draws V into shade and its clear rays into clears,
// then draws the
// catcher first in its main pass, which draws only the instances that are neither
// cast-only nor markers; so does a pick's probe. With no ground or no shadow a
// cast-only instance draws nothing. A draw with markers keeps its main pass's colour
// and draws them over it in a pass of their own that resolves it into the
// canvas's, against overlay, a 4x depth texture of the drawing buffer's size
// cleared to 1, made by a submitted draw with markers when none of the drawing
// buffer's size is held, and released by a submitted draw without markers; a
// pick's probe likewise draws them over its texel in a
// pass of their own, against its texel depth cleared again. occlude draws its
// boxes against the depth, and their footprints into the quarter target, at
// shade's top left, against clears when the last draw drew a
// shadow and marks are held, in passes of at most QUERIES occlusion queries,
// one per box, and reads the resolved sample counts back through buffers of
// its own, released once read, so a box passes a test when any sample does.
// pick, single-sample, submits its probe draws of the last draw's runs and
// markers before it returns, with that draw's instances and section written ahead
// of it when that draw is held, so queue order puts it after that draw's
// writes and before any later write, and maps the pixel by the drawing
// buffer's size when it is called,
// the size pointer events give. A buffer destroyed while a submitted pick uses
// it lives until the pick's work completes (WebGPU's destroy).
//
// The renderer holds a draw back while another draw or a pick's probe is on
// the GPU, unless a need submits it: a machine over state, step(input, value)
// its one entry. Draws and probes are numbered as submitted (sent). The
// states are
//   idle     no draw or probe on the GPU
//   busy     last is submitted, and the done of the latest draw or probe has
//            not arrived
//   waiting  a draw or probe is on the GPU and last, a later draw, is not
//            submitted
//   ended    the renderer is released
// and the inputs
//   draw     a draw record was read; last is its frame, which holds the
//            draw's number in record order
//   probe    a pick's probe of last, encode answering its command buffer
//   done     the GPU finished draw or probe n submitted (onSubmittedWorkDone)
//   need     an occlude, which reads last's depth, is about to submit, or a
//            ground of none is about to destroy the shadow targets
//   release  renderer.release
// The table:
//   idle     draw: submit, busy
//            probe: send the probe, busy
//   busy     draw: waiting
//            probe: send the probe
//            done n: idle when n is sent, last's draw then on screen
//            (screened)
//   waiting  draw: none, as last is already replaced
//            probe: write last's instances and section, send the probe
//            done n: when n is sent, idle, then submit, busy
//            need: submit, busy
// Every state but ended goes to ended on release; every other pairing is
// none. A probe thus never submits a held frame: while last is held it
// writes last's instances and section itself, and a draw read while a probe is
// on the GPU is held, as behind a draw, until the latest submission's done.
// An older done arrives only after a need or a probe put two submissions on
// the GPU, and dones settle in submission order, so none reaches idle early.
// A throw while a record is read leaves the state; a throw in a done
// reaches fail with the state idle.
function setup(canvas, context, device, release, fail, screened) {
  device.lost.then((info) => fail(`WebGPU device lost: ${info.message}`));
  device.addEventListener("uncapturederror", (e) => fail(`WebGPU: ${e.error.message}`));
  const format = navigator.gpu.getPreferredCanvasFormat();
  context.configure({ device, format, alphaMode: "opaque" });
  const module = device.createShaderModule({ code: SHADER });
  const column = (k) =>
    ({ shaderLocation: 1 + k, offset: 12 * k, format: "float32x3" });
  const layouts = [
    { arrayStride: 12, attributes: [
      { shaderLocation: 0, offset: 0, format: "uint16x4" },
      { shaderLocation: 6, offset: 8, format: "snorm16x2" }] },
    { arrayStride: PLACED, stepMode: "instance", attributes: [
      column(0), column(1), column(2), column(3),
      { shaderLocation: 5, offset: 52, format: "uint32x3" },
      { shaderLocation: 7, offset: 64, format: "unorm8x4" },
      { shaderLocation: 8, offset: 68, format: "unorm16x2" },
      { shaderLocation: 9, offset: INSTANCE, format: "uint32x3" }] },
  ];
  const pipeline = device.createRenderPipeline({
    layout: "auto",
    vertex: { module, entryPoint: "vs", buffers: layouts },
    fragment: { module, entryPoint: "fs", targets: [{ format }] },
    primitive: { topology: "triangle-list", cullMode: "none" },
    depthStencil: { format: "depth24plus", depthWriteEnabled: true, depthCompare: "less" },
    multisample: { count: 4 },
  });
  const prober = device.createRenderPipeline({
    layout: "auto",
    vertex: { module, entryPoint: "vs", buffers: layouts },
    fragment: { module, entryPoint: "hit", targets: [{ format: "rgba32uint" }] },
    primitive: { topology: "triangle-list", cullMode: "none" },
    depthStencil: { format: "depth24plus", depthWriteEnabled: true, depthCompare: "less" },
  });
  const boxVertex = {
    module,
    entryPoint: "box",
    buffers: [{ arrayStride: 24, stepMode: "instance", attributes: [
      { shaderLocation: 0, offset: 0, format: "float32x3" },
      { shaderLocation: 1, offset: 12, format: "float32x3" }] }],
  };
  // The box test may answer a hidden box visible, never a visible one
  // hidden. A box face flush with a drawn surface is rasterized from other
  // corners than the surface, so its depth rounds apart from the surface's,
  // farther at some samples, and on a surface tilted against the view a
  // small box can lose every sample; the bias moves boxes toward the camera
  // by a depth unit plus the face's depth slope per pixel, covering that.
  const occluder = device.createRenderPipeline({
    layout: "auto",
    vertex: boxVertex,
    primitive: { topology: "triangle-list", cullMode: "none" },
    depthStencil: { format: "depth24plus", depthWriteEnabled: false, depthCompare: "less-equal",
      depthBias: -1, depthBiasSlopeScale: -1, depthBiasClamp: 0 },
    multisample: { count: 4 },
  });
  // The key test and the caster pass write no pixel: a render pass needs an
  // attachment, which sets its size.
  const keyOccluder = device.createRenderPipeline({
    layout: "auto",
    vertex: { ...boxVertex, entryPoint: "footprint" },
    fragment: { module, entryPoint: "crossed", targets: [{ format: "r8unorm", writeMask: 0 }] },
    primitive: { topology: "triangle-list", cullMode: "none" },
  });
  const caster = device.createRenderPipeline({
    layout: "auto",
    vertex: { module, entryPoint: "caster", buffers: [layouts[1]] },
    fragment: { module, entryPoint: "stamp", targets: [{ format: "r8unorm", writeMask: 0 }] },
    primitive: { topology: "triangle-list", cullMode: "none" },
  });
  const halver = device.createComputePipeline({ layout: "auto",
    compute: { module, entryPoint: "halve" } });
  const shader = device.createRenderPipeline({
    layout: "auto",
    vertex: { module, entryPoint: "ground" },
    fragment: { module, entryPoint: "seen", targets: [{ format: "r8unorm" }, { format: "r32uint" }] },
    primitive: { topology: "triangle-list", cullMode: "none" },
  });
  const catcher = device.createRenderPipeline({
    layout: "auto",
    vertex: { module, entryPoint: "ground" },
    fragment: { module, entryPoint: "shadow", targets: [{ format }] },
    primitive: { topology: "triangle-list", cullMode: "none" },
    depthStencil: { format: "depth24plus", depthWriteEnabled: false, depthCompare: "always" },
    multisample: { count: 4 },
  });
  const filtered = device.createSampler({ magFilter: "linear", minFilter: "linear" });
  const { UNIFORM, STORAGE, VERTEX, INDEX, COPY_DST, COPY_SRC, QUERY_RESOLVE, MAP_READ } =
    GPUBufferUsage;
  const matrix = device.createBuffer({ size: 64, usage: UNIFORM | COPY_DST });
  // cut's plane and paint, zeros, none, until a draw writes the section held.
  const cut = device.createBuffer({ size: 32, usage: UNIFORM | COPY_DST });
  let sectioned = new Float32Array(8);
  // The last view viewer gave, kept for a draw whose matrix is singular; each
  // write of it or studio's view to the view buffer takes it to f32.
  let seen = viewer(Float32Array.of(1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1));
  const view = device.createBuffer({ size: 112, usage: UNIFORM | COPY_DST,
    mappedAtCreation: true });
  new Float32Array(view.getMappedRange()).set(viewed(seen, keyAxes(seen)));
  view.unmap();
  const boxBind = device.createBindGroup({
    layout: occluder.getBindGroupLayout(0),
    entries: [{ binding: 0, resource: { buffer: matrix } },
      { binding: 11, resource: { buffer: cut } }],
  });
  const light = device.createBuffer({ size: 160, usage: UNIFORM | COPY_DST });
  const shadeMatrix = device.createBuffer({ size: 64, usage: UNIFORM | COPY_DST });
  let fit = null; // the ground record held, 10 or 21 f32, or null
  const bound = (user, entries) => device.createBindGroup({
    layout: user.getBindGroupLayout(0),
    entries: entries.map(([binding, resource]) => ({ binding, resource })),
  });
  // halve's uniform for each level it writes, 1 to the top.
  const halvings = Array.from({ length: Math.log2(SHADOW_SIDE) }, (_, k) => {
    const b = device.createBuffer({ size: 4, usage: UNIFORM | COPY_DST });
    device.queue.writeBuffer(b, 0, Uint32Array.of(k + 1));
    return b;
  });
  // The shadow's targets and the bind groups that name them, while a ground is
  // held.
  let shadows = null;
  const shaded = () => {
    const size = [Math.ceil(canvas.width / 2), Math.ceil(canvas.height / 2)];
    const usage = GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING;
    shadows.shade = device.createTexture({ format: "r8unorm", size, usage });
    shadows.clears = device.createTexture({ format: "r32uint", size, usage });
    const encoder = device.createCommandEncoder();
    encoder.beginRenderPass({ colorAttachments: [{ view: shadows.clears.createView(),
      clearValue: [ALL_CLEAR, 0, 0, 0], loadOp: "clear", storeOp: "store" }] }).end();
    device.queue.submit([encoder.finish()]);
    shadows.catcher = bound(catcher, [[0, { buffer: matrix }], [2, { buffer: view }],
      [3, { buffer: light }], [8, shadows.shade.createView()], [9, filtered]]);
    shadows.key = bound(keyOccluder, [[0, { buffer: shadeMatrix }], [3, { buffer: light }],
      [10, shadows.clears.createView()], [11, { buffer: cut }]]);
  };
  const shadowMap = () => {
    const area = device.createTexture({ size: [SHADOW_SIDE, SHADOW_SIDE],
      format: "r8unorm", usage: GPUTextureUsage.RENDER_ATTACHMENT });
    // Two u32s for each texel of every level, SHADOW_SIDE² + … + 1 of them.
    const marks = device.createBuffer({ size: 8 * (4 * SHADOW_SIDE ** 2 - 1) / 3,
      usage: STORAGE | COPY_DST });
    shadows = { area, marks,
      caster: bound(caster, [[3, { buffer: light }], [4, { buffer: marks }],
        [11, { buffer: cut }]]),
      halves: halvings.map((b) => bound(halver, [[5, { buffer: marks }], [6, { buffer: b }]])),
      seen: bound(shader, [[0, { buffer: shadeMatrix }], [3, { buffer: light }],
        [7, { buffer: marks }]]) };
    shaded();
  };
  const unshadow = () => {
    for (const name of ["area", "marks", "shade", "clears"]) shadows[name].destroy();
    shadows = null;
  };
  const probeMatrix = device.createBuffer({ size: 64, usage: UNIFORM | COPY_DST });
  const probeBind = device.createBindGroup({
    layout: prober.getBindGroupLayout(0),
    entries: [{ binding: 0, resource: { buffer: probeMatrix } },
      { binding: 11, resource: { buffer: cut } }],
  });
  const texel = device.createTexture({ size: [1, 1], format: "rgba32uint",
    usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.COPY_SRC });
  const texelDepth = device.createTexture({ size: [1, 1], format: "depth24plus",
    usage: GPUTextureUsage.RENDER_ATTACHMENT });
  const depthTexture = () => device.createTexture({
    size: [canvas.width, canvas.height], format: "depth24plus", sampleCount: 4,
    usage: GPUTextureUsage.RENDER_ATTACHMENT,
  });
  const colorTexture = () => device.createTexture({
    size: [canvas.width, canvas.height], format, sampleCount: 4,
    usage: GPUTextureUsage.RENDER_ATTACHMENT,
  });
  let depth = depthTexture();
  let color = colorTexture();
  let overlay = null;
  // A held handle -> { vertices, indices, count, origin, cast }, or null for
  // a failed mesh, which holds nothing and is not drawn.
  const meshes = new Map();
  let instances = null;
  let words = null;
  let bind = null;

  // buffer, or a buffer of at least size bytes in its place.
  const grown = (buffer, size, usage) => {
    if (buffer && buffer.size >= size) return buffer;
    buffer?.destroy();
    size = Math.max(size, 2 * (buffer?.size ?? 0));
    return device.createBuffer({ size, usage });
  };
  let highlit = new Uint32Array(0);
  const highlight = (bits) => { highlit = bits; };
  const written = (bits) => {
    const before = words;
    words = grown(words, Math.max(4, bits.byteLength), STORAGE | COPY_DST);
    if (bits.byteLength) device.queue.writeBuffer(words, 0, bits);
    if (words === before) return;
    bind = device.createBindGroup({
      layout: pipeline.getBindGroupLayout(0),
      entries: [{ binding: 0, resource: { buffer: matrix } },
        { binding: 1, resource: { buffer: words } },
        { binding: 2, resource: { buffer: view } },
        { binding: 11, resource: { buffer: cut } }],
    });
  };

  // A buffer holding the u16s, its size rounded up to 4 bytes, at least 4.
  const filled = (u16s, usage) => {
    const size = Math.max(4, Math.ceil(u16s.byteLength / 4) * 4);
    const buffer = device.createBuffer({ size, usage, mappedAtCreation: true });
    new Uint16Array(buffer.getMappedRange()).set(u16s);
    buffer.unmap();
    return buffer;
  };
  // A failed mesh holds nothing: the vertex buffer goes if the index
  // buffer's creation throws.
  const mesh = (handle, vertexCount, triangleCount, origin, vertices,
      triangles) => {
    const held = filled(vertices, VERTEX | STORAGE);
    let indices;
    try {
      indices = filled(triangles, INDEX | STORAGE);
    } catch (e) {
      held.destroy();
      throw e;
    }
    const cast = device.createBindGroup({ layout: caster.getBindGroupLayout(1), entries: [
      { binding: 0, resource: { buffer: held } }, { binding: 1, resource: { buffer: indices } }] });
    meshes.set(handle, { vertices: held, indices, count: 3 * triangleCount,
      origin: origin.slice(), cast });
  };
  // A mesh whose creation threw after turn.js took its handle as held is
  // held as failed until its unmesh.
  const failed = (handle) => { meshes.set(handle, null); };
  const unmesh = (handle) => {
    const held = meshes.get(handle);
    if (held !== null) {
      held.vertices.destroy();
      held.indices.destroy();
    }
    meshes.delete(handle);
  };

  const ground = (held) => {
    fit = held && held.slice();
    if (fit && !shadows) shadowMap();
    if (!fit && shadows) {
      step("need");
      unshadow();
    }
  };

  // A section's plane, four f32, and colour, its r, g and b bytes, held for
  // the next draws; null for none.
  const section = (plane, colour) => {
    sectioned = plane ? Float32Array.of(...plane, ...Array.from(colour, (v) => v / 255), 1) :
      new Float32Array(8);
  };

  // The last draw read: the frame submit draws and a pick or occlude reads;
  // null before the first.
  let last = null;

  // insts, count instances of held meshes (turn.js), draw n in record order;
  // a count of 0 clears.
  const draw = (insts, count, clip, n) => {
    const [ordered, runs, casts, markers] = grouped(insts, count,
      (h) => {
        const held = meshes.get(h);
        return held === null ? null : held.origin;
      });
    const copy = new Float32Array(clip.slice().buffer);
    seen = viewer(copy) ?? seen;
    const axes = fit ? [...seen.slice(0, 4), ...fit.subarray(4, 7), 0,
      ...fit.subarray(0, 3), 0, ...fit.subarray(7, 10), 0] : seen;
    const key = keyAxes(seen);
    const keyed = fit !== null && fit.length === 21 ? lit(fit, key) : null;
    last = { ordered, runs, casts, markers, count, clip: copy, view: viewed(axes, key),
      cut: sectioned, light: keyed, cast: keyed !== null, words: highlit, n };
    step("draw");
  };

  // Writes last's instances and section, all a probe reads of it but probeMatrix.
  const current = () => {
    const { ordered, count } = last;
    if (count) {
      instances = grown(instances, ordered.byteLength, VERTEX | COPY_DST);
      device.queue.writeBuffer(instances, 0, ordered);
    }
    device.queue.writeBuffer(cut, 0, last.cut);
  };

  // Numbers the work just submitted, stepping done with its number once the
  // GPU has finished it.
  const counted = () => {
    const n = ++sent;
    const settle = () => step("done", n);
    device.queue.onSubmittedWorkDone().then(settle, settle).catch(fail);
  };

  // Draws last: writes its buffers, encodes and submits its passes.
  const submit = () => {
    const { runs, casts, markers, count, clip, cast } = last;
    current();
    device.queue.writeBuffer(matrix, 0, clip);
    device.queue.writeBuffer(view, 0, last.view);
    written(last.words);
    const encoder = device.createCommandEncoder();
    if (cast) {
      const [w, h] = [Math.ceil(canvas.width / 2), Math.ceil(canvas.height / 2)];
      if (shadows.shade.width !== w || shadows.shade.height !== h) {
        shadows.shade.destroy();
        shadows.clears.destroy();
        shaded();
      }
      const { area, marks, shade, clears } = shadows;
      device.queue.writeBuffer(light, 0, last.light);
      // shade's texel is two pixels square, so it overruns an odd canvas.
      device.queue.writeBuffer(shadeMatrix, 0,
        windowed(0, 0, 2 * shade.width, 2 * shade.height));
      // halve writes every texel above level 0.
      encoder.clearBuffer(marks, 0, 8 * SHADOW_SIDE ** 2);
      const casting = encoder.beginRenderPass({ colorAttachments: [{
        view: area.createView(), loadOp: "clear", storeOp: "discard" }] });
      casting.setPipeline(caster);
      casting.setBindGroup(0, shadows.caster);
      if (count) casting.setVertexBuffer(0, instances);
      for (const [handle, first, n] of [...runs, ...casts]) {
        const { cast, count: indexCount } = meshes.get(handle);
        casting.setBindGroup(1, cast);
        casting.draw(indexCount, n, 0, first);
      }
      casting.end();
      const halving = encoder.beginComputePass();
      const run = (bound, side) => {
        halving.setBindGroup(0, bound);
        halving.dispatchWorkgroups(Math.ceil(side / 8), Math.ceil(side / 8));
      };
      halving.setPipeline(halver);
      shadows.halves.forEach((bound, k) => run(bound, SHADOW_SIDE >> (k + 1)));
      halving.end();
      const shading = encoder.beginRenderPass({ colorAttachments: [{
        view: shade.createView(), clearValue: [1, 1, 1, 1], loadOp: "clear", storeOp: "store" }, {
        view: clears.createView(), clearValue: [ALL_CLEAR, 0, 0, 0], loadOp: "clear",
        storeOp: "store" }] });
      shading.setPipeline(shader);
      shading.setBindGroup(0, shadows.seen);
      shading.draw(6);
      shading.end();
    }
    if (depth.width !== canvas.width || depth.height !== canvas.height) {
      depth.destroy();
      color.destroy();
      depth = depthTexture();
      color = colorTexture();
    }
    const canvasView = context.getCurrentTexture().createView();
    const marked = markers.length > 0;
    if (overlay && (!marked || overlay.width !== canvas.width || overlay.height !== canvas.height)) {
      overlay.destroy();
      overlay = null;
    }
    if (marked && !overlay) overlay = depthTexture();
    const pass = encoder.beginRenderPass({
      colorAttachments: [{
        view: color.createView(),
        resolveTarget: marked ? undefined : canvasView,
        clearValue: [1, 1, 1, 1],
        loadOp: "clear",
        storeOp: marked ? "store" : "discard",
      }],
      depthStencilAttachment: { view: depth.createView(), depthClearValue: 1, depthLoadOp: "clear", depthStoreOp: "store" },
    });
    if (cast) {
      pass.setPipeline(catcher);
      pass.setBindGroup(0, shadows.catcher);
      pass.draw(6);
    }
    drawn(pass, pipeline, bind, count ? instances : null, runs);
    pass.end();
    if (marked) {
      const over = encoder.beginRenderPass({
        colorAttachments: [{ view: color.createView(), resolveTarget: canvasView,
          loadOp: "load", storeOp: "discard" }],
        depthStencilAttachment: { view: overlay.createView(), depthClearValue: 1,
          depthLoadOp: "clear", depthStoreOp: "discard" },
      });
      drawn(over, pipeline, bind, instances, markers);
      over.end();
    }
    device.queue.submit([encoder.finish()]);
    counted();
  };

  // Encodes into pass, through pipeline and bind group, one indexed instanced
  // draw of each [handle, first, count] run of the instance buffer placed.
  function drawn(pass, through, group, placed, list) {
    pass.setPipeline(through);
    pass.setBindGroup(0, group);
    if (placed) pass.setVertexBuffer(1, placed);
    for (const [handle, first, n] of list) {
      const { vertices, indices, count } = meshes.get(handle);
      pass.setVertexBuffer(0, vertices);
      pass.setIndexBuffer(indices, "uint16");
      pass.drawIndexed(count, n, 0, 0, first);
    }
  }

  let state = "idle";
  let sent = 0; // the draws and probes submitted
  const none = () => {};
  const sending = () => {
    submit();
    state = "busy";
  };
  const probing = (encode) => {
    device.queue.submit([encode()]);
    counted();
  };
  const ended = () => { state = "ended"; };
  // state -> input -> transition(value); every input in every state.
  const table = {
    idle: {
      draw: sending,
      probe: (encode) => {
        probing(encode);
        state = "busy";
      },
      done: none,
      need: none,
      release: ended,
    },
    busy: {
      draw: () => { state = "waiting"; },
      probe: probing,
      done: (n) => {
        if (n !== sent) return;
        state = "idle";
        screened(last.n);
      },
      need: none,
      release: ended,
    },
    waiting: {
      draw: none,
      probe: (encode) => {
        current();
        probing(encode);
      },
      done: (n) => {
        if (n !== sent) return;
        state = "idle";
        sending();
      },
      need: sending,
      release: ended,
    },
    ended: { draw: none, probe: none, done: none, need: none, release: none },
  };
  function step(input, value) {
    table[state][input](value);
  }

  // boxes, six f32 each, lowest corner then highest -> a byte per box: 1 when
  // any of its samples passed the last draw's depth, plus 2 when a ray of V
  // crosses it and no marked slice: a box without 2 can go and leave V as is.
  const occlude = async (boxes) => {
    const count = boxes.length / 6;
    if (count === 0) return new Uint8Array(0);
    step("need");
    const held = device.createBuffer({ size: boxes.byteLength, usage: VERTEX, mappedAtCreation: true });
    new Float32Array(held.getMappedRange()).set(boxes);
    held.unmap();
    // A test's bit is its place here: its pipeline, bind group, vertex count,
    // attachments and, for the key test, the quarter target's size, to which
    // a scissor keeps its draw.
    const tests = [[occluder, boxBind, 36, () => ({ colorAttachments: [],
      depthStencilAttachment: { view: depth.createView(), depthReadOnly: true } })]];
    if (last.cast && shadows) tests.push([keyOccluder, shadows.key, 6 * 256, () => ({
      colorAttachments: [{ view: shadows.shade.createView(), loadOp: "load", storeOp: "store" }] }),
      [Math.ceil(shadows.shade.width / 4), Math.ceil(shadows.shade.height / 4)]]);
    // A test's counts, the u64s rounded up to the 256 bytes a resolve aligns to.
    const span = 256 * Math.ceil(count / 32);
    const size = tests.length * span;
    const resolved = device.createBuffer({ size, usage: QUERY_RESOLVE | COPY_SRC });
    const read = device.createBuffer({ size, usage: MAP_READ | COPY_DST });
    const sets = [];
    try {
      const encoder = device.createCommandEncoder();
      for (let first = 0; first < count; first += QUERIES) {
        const n = Math.min(QUERIES, count - first);
        tests.forEach(([tester, bound, vertices, attachments, quarter], t) => {
          const set = device.createQuerySet({ type: "occlusion", count: n });
          sets.push(set);
          const pass = encoder.beginRenderPass({ ...attachments(), occlusionQuerySet: set });
          pass.setPipeline(tester);
          pass.setBindGroup(0, bound);
          pass.setVertexBuffer(0, held);
          if (quarter) pass.setScissorRect(0, 0, ...quarter);
          for (let i = 0; i < n; i++) {
            pass.beginOcclusionQuery(i);
            pass.draw(vertices, 1, 0, first + i);
            pass.endOcclusionQuery();
          }
          pass.end();
          // first is a multiple of QUERIES, so the offset is 256-aligned.
          encoder.resolveQuerySet(set, 0, n, resolved, t * span + 8 * first);
        });
      }
      encoder.copyBufferToBuffer(resolved, 0, read, 0, size);
      device.queue.submit([encoder.finish()]);
      await read.mapAsync(GPUMapMode.READ);
      const passed = new BigUint64Array(read.getMappedRange());
      return Uint8Array.from({ length: count }, (_, i) => tests.reduce((bits, _, t) =>
        bits | (passed[t * span / 8 + i] > 0n ? 1 << t : 0), 0));
    } finally {
      for (const resource of [held, resolved, read, ...sets]) resource.destroy();
    }
  };

  // The last draw's matrix composed with the map of the w by h pixels of the
  // canvas at px, py, which may overrun it, onto a whole target.
  const windowed = (px, py, w, h) => {
    const out = new Float32Array(16);
    const [W, H] = [canvas.width, canvas.height];
    for (let k = 0; k < 16; k += 4) {
      const [x, y, z, d] = last.clip.subarray(k, k + 4);
      out.set([(W * x + (W - 2 * px - w) * d) / w,
        (H * y + (h - H + 2 * py) * d) / h, z, d], k);
    }
    return out;
  };

  // [instance, face, depthBits] at pixel x, y (BigInts) of the last draw.
  const pick = async (x, y) => {
    const [width, height] = [canvas.width, canvas.height];
    if (!(last?.runs.length || last?.markers.length) || x < 0n || y < 0n ||
        x >= BigInt(width) || y >= BigInt(height))
      return NONE;
    device.queue.writeBuffer(probeMatrix, 0, windowed(Number(x), Number(y), 1, 1));
    const read = device.createBuffer({ size: 16, usage: MAP_READ | COPY_DST });
    try {
      // Encoded once the step has written what it reads, into instances as it
      // is then.
      step("probe", () => {
        const encoder = device.createCommandEncoder();
        // The drawn instances, then any markers over them.
        const passes = [[last.runs, "clear"],
          ...(last.markers.length ? [[last.markers, "load"]] : [])];
        for (const [list, loadOp] of passes) {
          const pass = encoder.beginRenderPass({
            colorAttachments: [{ view: texel.createView(), clearValue: [0, 0, 0, 0],
              loadOp, storeOp: "store" }],
            depthStencilAttachment: { view: texelDepth.createView(),
              depthClearValue: 1, depthLoadOp: "clear", depthStoreOp: "discard" },
          });
          drawn(pass, prober, probeBind, instances, list);
          pass.end();
        }
        encoder.copyTextureToBuffer({ texture: texel }, { buffer: read }, [1, 1]);
        return encoder.finish();
      });
      await read.mapAsync(GPUMapMode.READ);
      const [id, face, depth, hit] = new Uint32Array(read.getMappedRange());
      return hit ? [id, face, depth] : NONE;
    } finally {
      read.destroy();
    }
  };

  return { mesh, failed, unmesh, highlight, ground, section, draw, pick, occlude,
    release: () => {
      step("release");
      release();
    } };
}

function modifiers(e) {
  return (e.shiftKey ? 1 : 0) | (e.ctrlKey ? 2 : 0) |
    (e.altKey ? 4 : 0) | (e.metaKey ? 8 : 0);
}

// devicePixelRatio in thousandths, at least 1: a resize turn's a.
function ratio() {
  return Math.max(1, Math.round(devicePixelRatio * 1000));
}

// The canvas's displayed box in device pixels.
function drawingSize(canvas) {
  const box = canvas.getBoundingClientRect();
  return [
    Math.max(1, Math.round(box.width * devicePixelRatio)),
    Math.max(1, Math.round(box.height * devicePixelRatio)),
  ];
}

// A point x, y in CSS pixels from the canvas's displayed top-left, as the
// drawing buffer's pixel.
function bufferAt(canvas, r, x, y) {
  return [Math.floor((x * canvas.width) / r.width),
    Math.floor((y * canvas.height) / r.height)];
}
// A pointer's position in the rectangle the canvas is displayed in, scaled to
// its drawing buffer.
function at(canvas, e) {
  const r = canvas.getBoundingClientRect();
  return bufferAt(canvas, r, e.clientX - r.left, e.clientY - r.top);
}

// setTimeout's largest delay; a longer after waits in steps of it.
const MAX_DELAY = 2 ** 31 - 1;

const ID_HEX = /^[0-9a-fA-F]{32}$/;

// The identities, 32 hex digits each, as the packed 16-byte list turn.js sends.
function packed(ids) {
  if (!Array.isArray(ids)) throw new TypeError("identities must be an array of 32-hex-digit strings");
  const bytes = new Uint8Array(ids.length * 16);
  // By index, so a hole reads as undefined and is rejected.
  for (let i = 0; i < ids.length; i++) {
    const id = ids[i];
    if (typeof id !== "string" || !ID_HEX.test(id))
      throw new TypeError(`identity ${i} is not 32 hex digits: ${typeof id === "string" ? JSON.stringify(id) : typeof id}`);
    for (let k = 0; k < 16; k++) bytes[i * 16 + k] = parseInt(id.slice(2 * k, 2 * k + 2), 16);
  }
  return bytes;
}

function sceneBytes(scene) {
  if (scene instanceof ArrayBuffer) return new Uint8Array(scene);
  if (scene instanceof Uint8Array) return scene;
  throw new TypeError("a scene is an ArrayBuffer or a Uint8Array");
}

// The labels whose points matrix m, column-major, takes inside the clip volume
// (turn.js), each {text, x, y} at its point's place in a w by h box from its
// top-left.
function projected(labels, m, w, h) {
  const placed = [];
  for (const { x, y, z, text } of labels) {
    const [cx, cy, cz, cw] = [0, 1, 2, 3].map((i) =>
      m[i] * x + m[4 + i] * y + m[8 + i] * z + m[12 + i]);
    if (cw > 0 && Math.abs(cx) <= cw && Math.abs(cy) <= cw && cz >= 0 && cz <= cw)
      placed.push({ text, x: (cx / cw + 1) * w / 2, y: (1 - cy / cw) * h / 2 });
  }
  return placed;
}


export async function mount(canvas, { Module, module: url, fetch: load, rpc, onTree, onToolbar, onText, onSvg,
  onInput, onLabels, onBusy }) {
  // The caller's callbacks wait in held, each as a call, in call order, until
  // deliver runs them in a task queued as mount resolves; held is null after.
  let held = [];
  const hold = (fn) => (...args) => {
    if (held) held.push(() => fn(...args));
    else fn(...args);
  };
  [onTree, onToolbar, onText, onSvg, onInput, onLabels, onBusy] =
    [onTree, onToolbar, onText, onSvg, onInput, onLabels, onBusy].map(hold);
  // One signal aborts the outstanding fetches and removes every listener.
  const ending = new AbortController();
  const { signal } = ending;
  let phase = "waiting"; // the device's phase, step's machine (below)
  let renderer = null; // the renderer, once the device exists
  let observer = null;
  let module = null;
  let starting = null; // the renderer's promise
  let frame = 0; // the animation frame that sends the held moves, or 0
  const timers = new Set();
  const due = []; // the tokens whose ms passed while the document was hidden
  const files = new Map(); // a file number -> its File

  const fail = (e) => {
    if (phase === "ended") return;
    onText(String(e), true);
    console.error(e);
  };
  const live = (fn) => (...args) => (phase === "ended" ? undefined : fn(...args));
  const answer = async (path, init) => {
    const r = await load(path, { ...init, signal });
    return { status: r.status, bytes: new Uint8Array(await r.arrayBuffer()) };
  };

  let shown = false; // an svg record's image shows in the canvas's place
  let labels = []; // the labels record held, turn.js's entries
  let clip = null; // the last draw's matrix, copied; null before the first
  // Sends onLabels the held labels through clip in the canvas's CSS box as it
  // is now; each draw, labels and svg record and each resize calls it.
  const place = () => {
    const box = canvas.getBoundingClientRect();
    onLabels(shown || !clip ? [] : projected(labels, clip, box.width, box.height));
  };

  // The rest machine: whether the view the module states settled (turn.js
  // record 22) is on screen. Draw and svg records, each a draw here, are
  // numbered from 1 as read; named is the draw the latest settled record
  // names, and screened the latest draw on screen: a draw record's once the
  // GPU machine's done took it to idle (setup), an svg's once onSvg's
  // painted is called. A lost device settles that done too, so a draw it
  // never finished can count as on screen, the loss reaching onText; an
  // image that fails to decode counts as well, the failure reaching the page.
  // An svg's image can be painted before an earlier draw's done, so screened
  // only grows. States:
  //   none  no settled record yet
  //   busy  a draw, a settled of 0 or a scrolled post came after named's
  //         settled, or named is not on screen
  //   rest  named is the last draw read, and it is on screen
  // Inputs: a draw, a settled record, a draw on screen and a scrolled post,
  // the page's ask for tree entries, which counts as a settled of 0: a
  // settled stated before the module saw the ask never rests the view. Each
  // runs mark, which enters busy or rest by those numbers, telling onBusy of
  // a change and, in rest, of a settled record's new shown mark or fault.
  // none is left only by settled, and never entered again.
  let read = 0; // the draws read
  let named = 0; // the draw the latest settled of 1 names, -1 after a
                 // settled of 0 or a scrolled post, 0 in none
  let shows = 0n; // the shown mark of the latest settled of 1
  let faults = false; // and whether it shows a fault in that mark's place
  let screened = 0; // the latest draw on screen
  let said; // what onBusy last had: undefined in none, true in busy, the shown mark in rest
  let saidFault = false; // and, in rest, its fault
  const mark = () => {
    if (named === 0) return;
    const now = read !== named || screened !== named ? true : shows;
    if (now === said && (now === true || faults === saidFault)) return;
    said = now;
    saidFault = faults;
    if (now === true) onBusy(true);
    else onBusy(false, now, faults);
  };
  // Draw n is on screen. Made here, outside the try below, so the renderer's
  // closures, which a device outliving dispose keeps, reach no block variable
  // of that try, which holds the module's promise; so is painted(n), svg n's
  // onSvg callback, which a failed mount's held keeps.
  const onScreen = live((n) => {
    screened = Math.max(screened, n);
    mark();
  });
  const painted = (n) => () => onScreen(n);
  // A scrolled post, which leaves none as it is.
  const scrolled = () => {
    if (named === 0) return;
    named = -1;
    mark();
  };

  const dispose = () => {
    if (!step("end")) return;
    ending.abort();
    for (const timer of timers) clearTimeout(timer);
    timers.clear();
    cancelAnimationFrame(frame);
    observer?.disconnect();
    module?.end();
    canvas.style.visibility = "";
    module = null;
  };

  // The module starts while the device is made, so the renderer's calls it
  // makes before the phase is running wait here, each as { run, lost,
  // reject }, in record order; the device's arrival runs them all before any later call,
  // so each reads the state its record left (turn.js). Every argument is a
  // copy turn.js or draw made, never the module's memory. A waiting call has
  // already returned to turn.js, so a mesh among them is held there: one
  // whose creation throws as they run is held by the renderer as failed,
  // which its draws skip and its unmesh releases.
  const waiting = [];
  // Runs call(renderer) now while running, else once running, its throw then
  // reaching fail as a run's throw does, after lost(renderer) when given.
  // Ended drops it.
  const use = (call, lost) => {
    if (phase === "running") return call(renderer);
    if (phase !== "ended") waiting.push({ run: call, lost, reject: () => {} });
  };
  // A pick's or an occlude's answer, now while running, else once running; a
  // device that fails rejects it. Ended drops it, answering undefined.
  const ask = (call) => {
    if (phase === "running") return call(renderer);
    if (phase === "ended") return undefined;
    return new Promise((resolve, reject) => {
      waiting.push({
        run: (made) => {
          try {
            resolve(call(made));
          } catch (e) {
            reject(e);
          }
        },
        reject,
      });
    });
  };
  // Runs what waits on made, in order, for step to then make made the
  // running renderer. A waiting call's throw reaches fail after its lost;
  // arrive undoes nothing it did, and the calls after it still run.
  const arrive = (made) => {
    for (const { run, lost } of waiting) {
      try {
        run(made);
      } catch (e) {
        lost?.(made);
        fail(e);
      }
    }
    waiting.length = 0;
  };
  // The device's phase is one machine, and step is the only place it moves.
  // States:
  //   waiting  the device is being made; calls wait
  //   ready    the device exists; calls wait until start or resumed runs them
  //   running  the device is the renderer; calls run at once
  //   ended    disposed; calls are dropped
  // Inputs, and what each state does with them:
  //   made(r)      the device resolved. waiting -> ready, holding r.
  //                ended: ignored, as the mount's first catch releases r.
  //   start        the start is about to be sent. ready -> running, after
  //                running what waits, so the start's calls run at once and
  //                their throws reach the start turn. waiting: ignored, as
  //                resumed runs what waits.
  //   resumed      the mount's await of the device resumed. made's reaction
  //                runs first, so this meets ready when the device was made
  //                after the start: ready -> running, as start does. running:
  //                ignored.
  //   rejected(e)  the mount's await of the device threw e. waiting stays,
  //                its picks and occludes rejected with e and the rest
  //                dropped; the mount's dispose follows.
  //   end          dispose. waiting, ready or running -> ended, releasing a
  //                running renderer; a ready one is the mount's first
  //                catch's to release. ended: ignored, answering false.
  // Any other pair is a defect here and throws. Answers whether the input
  // was taken.
  const step = (input, value) => {
    switch (`${phase} ${input}`) {
      case "waiting made":
        renderer = value;
        phase = "ready";
        return true;
      case "ready start":
      case "ready resumed":
        arrive(renderer);
        phase = "running";
        return true;
      case "waiting rejected":
        for (const { reject } of waiting.splice(0)) reject(value);
        return true;
      case "waiting end":
      case "ready end":
      case "running end":
        if (phase === "running") renderer.release();
        renderer = null;
        phase = "ended";
        return true;
      case "ended made":
      case "waiting start":
      case "running resumed":
      case "ended end":
        return false;
      default:
        throw new Error(`the view's device: ${input} while ${phase}`);
    }
  };

  try {
    [canvas.width, canvas.height] = drawingSize(canvas);
    const host = {
      hello: () => {},
      fetch: async (path) => {
        const r = await load(path, { signal });
        if (!r.ok) throw new Error(`${path}: ${r.status} ${r.statusText}`);
        return new Uint8Array(await r.arrayBuffer());
      },
      // Answers every status: the module reads it.
      post: (path, body) => answer(path, { method: "POST", body }),
      request: (method, path, body) => answer(path, body.length ? { method, body } : { method }),
      rpc: (method, params) => rpc(method, params),
      after: (ms, token) => wait(Number(ms), token),
      read: async (file, offset, length) =>
        new Uint8Array(await files.get(Number(file)).slice(Number(offset), Number(offset + length)).arrayBuffer()),
      error: fail,
      mesh: live((...args) =>
        use((made) => made.mesh(...args), (made) => made.failed(args[0]))),
      unmesh: live((handle) => use((made) => made.unmesh(handle))),
      highlight: live((words) => use((made) => made.highlight(words))),
      ground: live((held) => use((made) => made.ground(held))),
      section: live((plane, colour) => use((made) => made.section(plane, colour))),
      pick: live((x, y) => ask((made) => made.pick(x, y))),
      occlude: live((boxes) => ask((made) => made.occlude(boxes))),
      draw: live((instances, count, matrix) => {
        if (shown) {
          shown = false;
          // Visibility keeps the canvas's layout and drawing-buffer size stable.
          canvas.style.visibility = "visible";
          onSvg(null);
        }
        // The matrix names the module's memory, which a later run rewrites:
        // a draw that waits for the renderer holds this copy.
        const copy = new Float32Array(matrix.slice().buffer);
        const n = ++read;
        use((made) => made.draw(instances, count, copy, n));
        clip = copy;
        place();
        mark();
      }),
      settled: live((rest, b, fault) => {
        named = rest ? read : -1;
        if (rest) [shows, faults] = [b, fault];
        mark();
      }),
      labels: live((held) => {
        labels = held;
        place();
      }),
      svg: live((bytes) => {
        shown = true;
        canvas.style.visibility = "hidden";
        const n = ++read;
        onSvg(bytes, painted(n));
        place();
        mark();
      }),
      input: live(onInput),
      text: live((s) => onText(s, false)),
      tree: live(onTree),
      toolbar: live(onToolbar),
      size: () => [canvas.width, canvas.height],
      ratio,
    };
    // The module starts once it is loaded, whether or not the device exists
    // yet. A device failure before then rejects the mount at once; a load
    // failure ends the adapter's retries and rejects it once a device being
    // made has been released (below).
    starting = gpu(canvas, fail, signal, onScreen);
    starting.then((made) => step("made", made), () => {});
    const loading = (async () => {
      const r = await load(url, { signal });
      if (!r.ok) throw new Error(`${url}: ${r.status} ${r.statusText}`);
      return Module.load(await r.arrayBuffer(), host);
    })();
    module = await Promise.race([loading, starting.then(() => loading)]);
  } catch (e) {
    // dispose ends the adapter's retries. A device made all the same is out of
    // dispose's reach: it is released before mount rejects.
    dispose();
    await starting?.then((made) => made.release(), () => {});
    throw e;
  }

  const send = async (turn) => {
    try {
      await turn();
    } catch (e) {
      fail(e);
    }
  };
  const on = (type, fn, options = {}) => canvas.addEventListener(type, fn, { ...options, signal });

  const tick = (token) => send(() => module.tick(token));
  function wait(ms, token) {
    const step = Math.min(ms, MAX_DELAY);
    const timer = setTimeout(() => {
      timers.delete(timer);
      if (ms > step) wait(ms - step, token);
      else if (document.visibilityState === "visible") tick(token);
      else due.push(token);
    }, step);
    timers.add(timer);
  }
  document.addEventListener("visibilitychange", () => {
    if (document.visibilityState === "visible") for (const token of due.splice(0)) tick(token);
  }, { signal });

  // A press captures its pointer, so the drag's moves and its release reach
  // the canvas even outside it. pointerup's buttons is 0, so the capture, not
  // the buttons, says the pointer is dragging.
  const active = new Set();
  // A dragging pointer's moves are held, the latest of each pointer as its
  // moved turn's x, y, buttons and mods, and sent as one moved turn per
  // pointer per animation frame. Every held move is sent before a pointer or
  // released turn, so the turns keep the order of the events.
  const moves = new Map();
  const flush = () => {
    for (const move of moves.values()) send(() => module.moved(...move));
    moves.clear();
  };
  const framed = () => {
    frame = 0;
    flush();
  };
  on("pointerdown", (e) => {
    canvas.focus({ preventScroll: true });
    canvas.setPointerCapture(e.pointerId);
    active.add(e.pointerId);
    flush();
    send(() => module.pointer(...at(canvas, e), e.buttons, modifiers(e)));
  });
  on("pointermove", (e) => {
    if (!active.has(e.pointerId)) return;
    moves.set(e.pointerId, [...at(canvas, e), e.buttons, modifiers(e)]);
    frame ||= requestAnimationFrame(framed);
  });
  const release = (e) => {
    if (!active.delete(e.pointerId)) return;
    flush();
    send(() => module.released(...at(canvas, e), 0, modifiers(e)));
  };
  on("pointerup", release);
  on("pointercancel", release);
  on("lostpointercapture", release);
  on("contextmenu", (e) => e.preventDefault());
  on("wheel", (e) => {
    e.preventDefault();
    const box = canvas.getBoundingClientRect();
    const line = parseFloat(getComputedStyle(canvas).lineHeight) || 16;
    const xUnit = e.deltaMode === 2 ? box.width : e.deltaMode === 1 ? line : 1;
    const yUnit = e.deltaMode === 2 ? box.height : e.deltaMode === 1 ? line : 1;
    send(() => module.wheel(
      Math.round(e.deltaX * xUnit * canvas.width / box.width),
      Math.round(e.deltaY * yUnit * canvas.height / box.height),
      ...at(canvas, e),
      modifiers(e),
    ));
  }, { passive: false });
  on("keydown", (e) => {
    if (!e.isComposing) send(() => module.key(e.key, modifiers(e)));
  });

  // A device that exists before the start is the renderer before it.
  step("start");
  // Enabled only before start: its first records may immediately disable it.
  onInput(true);
  // The start and light turns report their first failure once: a module
  // that ends at hello rejects both.
  send(() => Promise.all([module.start(), module.light(LIGHT)]));
  // The a the module was last told; 0 before the mount's first resize, so that
  // one always sends.
  let told = 0;
  // Places the labels at the canvas's CSS size, whether or not the module
  // draws again, then resizes the drawing buffer and sends a resize turn when
  // its size or devicePixelRatio changed.
  const resize = () => {
    place();
    const [width, height] = drawingSize(canvas);
    const sized = canvas.width === width && canvas.height === height;
    if (sized && ratio() === told) return;
    if (!sized) {
      canvas.width = width;
      canvas.height = height;
    }
    told = ratio();
    send(() => module.resize());
  };
  observer = new ResizeObserver(resize);
  observer.observe(canvas);
  window.addEventListener("resize", resize, { signal });
  // A move to another screen changes devicePixelRatio and no CSS size, so
  // neither listener above fires; the query matches only the current ratio, so
  // it is re-armed at each change.
  const watch = () => matchMedia(`(resolution: ${devicePixelRatio}dppx)`)
    .addEventListener("change", () => { watch(); resize(); }, { once: true, signal });
  watch();
  resize();

  // The mount resolves once the renderer exists. A device that fails rejects
  // the waiting picks and occludes and the mount, and dispose releases the
  // module and listeners the start made.
  try {
    await starting;
  } catch (e) {
    step("rejected", e);
    dispose();
    throw e;
  }
  step("resumed");

  const open = () => {
    if (phase === "ended") throw new Error("the viewport is disposed");
  };
  const view = {
    post(event) {
      open();
      switch (event.kind) {
        case "typed": return send(() => module.typed(event.text));
        case "control":
          return send(() => module.control(event.key, event.act));
        case "scrolled":
          scrolled();
          return send(() => module.scrolled(event.first, event.count));
        case "key": return send(() => module.key(event.key, 0));
        case "set": return send(() => module.set(event.key, event.text));
        default: throw new TypeError(`unknown viewport event ${event.kind}`);
      }
    },
    load(scene) {
      open();
      const bytes = sceneBytes(scene);
      return send(() => module.load(bytes));
    },
    focus(ids) {
      open();
      const bytes = packed(ids);
      return send(() => module.focus(bytes));
    },
    highlight(ids) {
      open();
      const bytes = packed(ids);
      return send(() => module.highlight(bytes));
    },
    notify(method, paramsJSON) {
      open();
      return send(() => module.notified(method, paramsJSON));
    },
    file(file) {
      open();
      if (!(file instanceof File)) throw new TypeError("viewport.file takes a File");
      const number = files.size + 1;
      files.set(number, file);
      return send(() => module.file(file.name, file.size, number));
    },
    async hit(x, y) {
      open();
      const box = canvas.getBoundingClientRect();
      if (shown || !(x >= 0 && y >= 0 && x < box.width && y < box.height)) return false;
      const [px, py] = bufferAt(canvas, box, x, y);
      const picked = await ask((made) => made.pick(BigInt(px), BigInt(py)));
      return picked !== undefined && picked[0] !== NONE[0];
    },
    dispose,
  };
  // Calls made while the held ones run, a turn a callback posts among them,
  // join held behind them, so the order stays the order of the calls. A
  // callback's throw reaches fail at once, past the hold, and a throw from
  // fail's own report is only logged, as it was in the turn that made it; a
  // dispose, by the caller or a callback, drops the rest.
  const deliver = () => {
    for (let i = 0; i < held.length && phase !== "ended"; i++) {
      try {
        held[i]();
      } catch (e) {
        const rest = held;
        held = null;
        try {
          fail(e);
        } catch (again) {
          console.error(again);
        }
        held = rest;
      }
    }
    held = null;
  };
  setTimeout(deliver);
  return view;
}
