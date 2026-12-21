// turn.js - the turn protocol between a host and a Habu Wasm module. The
// browser host (host.js) and the bun runner (host-cli.mjs) share it; it knows
// no DOM, GPU, network or file system.
//
// The module (src/arch/wasm/link.f) imports nothing and exports memory, run,
// throw-code, out-base, out-len, fault-kind, fault-addr, err-base, err-len and
// reserve. The module owns every byte of its memory, which may grow to
// memory32's 65536 pages. For each delivery the host calls reserve(length),
// which answers the address of fresh pages, at least one, or 0 when it rejects;
// the host copies the bytes there and runs the event that names them. The
// module frees them (src/lib/browser/event.f) once it no longer needs them. An
// empty delivery reserves nothing and is named 0, 0.
//
// PROTOCOL is this protocol's revision: any change to the module's exports,
// events or records, a kind added or removed included, raises it by one.
//
// An event is 72 bytes at the address hello names: kind, a, b, c, d, buttons,
// mods, x, y. Kinds: 0 start, 1 bytes, 2 pointer, 3 answered, 4 typed, 5 moved,
// 6 released, 7 wheel, 8 key, 9 resize, 10 control, 11 load, 12 focus,
// 13 highlight, 14 notified, 15 tick, 16 file, 17 chunk, 18 picked,
// 19 occluded, 20 light, 21 set, 22 inflated, 23 scrolled. c and d are the
// drawing buffer's width and height in device pixels except for answered,
// file, chunk, picked, occluded and inflated.
//   bytes, typed, key: a, b name the fetched bytes, the field's text or
//     KeyboardEvent.key (sent only while the canvas has focus, or by a page
//     control that names a key: a press of a toolbar button or item, record
//     18, sends its entry's key, mods 0)
//   pointer, moved, released: a, b are x, y from the canvas's top-left; the
//     canvas captures the pointer, so either may be negative or past the buffer
//   answered: a, b the response, c the status, d the request id, buttons and
//     mods the buffer size when the answer arrived; a tagged request's
//     transport failure is status 0 with String(error) as its body; a legacy
//     post's d, buttons and mods are 0. For an rpc, a, b name a u64 length n,
//     the n bytes of JSON (the result when c is 1, the error when c is 2,
//     String(error) when c is 0), then the bytes the call's answer carried
//   wheel: a, b signed device-pixel deltas, x, y the pointer's position as
//     pointer's a, b give it; resize: a the page's
//     devicePixelRatio, device pixels per CSS pixel (the screen's density
//     times the page zoom), in thousandths, at least 1; b 0
//   control: a is a tree entry's key (record 5), transient across sessions
//     and never a persistent identity; b is 0 when the person selects the
//     entry, 1 when they open it and 2 when they close it, which the module
//     answers by sending the tree again
//   load: a, b name the scene's bytes
//   focus, highlight: a, b name packed 16-byte identities, b a multiple of 16;
//     b 0 clears. What a scene or an identity means is the module's.
//   notified: a, b a u64 method length, the method, then the params JSON, all
//     UTF-8; one per host notification
//   tick: a the token of the after record that asked for it
//   file: a, b the file's UTF-8 name, c its size in bytes, d the host's
//     positive file number, valid while the module lives; one per file the
//     host numbers
//   chunk: a, b the bytes read, c the file number, d the offset; buttons 1, or
//     0 when the read failed, with a, b String(error)
//   picked: a the id (its u32 id in the draw) of the instance nearest at the
//     pick's pixel, or -1 for none; b the face there (the fourth u16 of the
//     triangle's first vertex, as the shader's face reads it), 0 for none; c
//     the bits of the f32 depth there, z in [0, 1] after the matrix (0
//     nearest), 1.0's bits for none; d the pick's id; buttons and mods the
//     drawing buffer's width and height when the answer arrived, as answered
//     gives them
//   occluded: a, b one byte per box of the occlude record, in its order: 1
//     when the box passed the view test, plus 2 when it passed the key test;
//     0 boxes answers 0 bytes. c 0, d the record's id, buttons and mods the
//     buffer size when the answer arrived
//   light: a, b name 48 bytes, twelve f32 in the view's coordinates (right,
//     up, back), as the key follows the camera: the key softbox's x
//     tangent, its y tangent and the unit direction toward the key, then the
//     softbox's half extents in x and y per unit along that direction and
//     the shadow map's side in texels; its x tangent square to the view's
//     up. Sent once, after start and before every other event
//   set: a, b a u64 key length, the key of a toolbar entry (record 18), then
//     the value's text, all UTF-8: a range's integer in decimal on each input,
//     a text entry's text on change. The page keeps no value of its own: the
//     module answers with a new toolbar
//   inflated: a, b the inflate record's expanded bytes, c its id; buttons 1,
//     or 0 when its bytes are not raw deflate or expand past its limit, with
//     a, b String(error)
//   scrolled: a is the index of the first tree entry (record 5) the page
//     shows, with its margin, and b their count; the module answers with a
//     tree whose entries are those, where the tree has them. A host with a
//     screen counts this event as a settled of 0 (record 22), so a module
//     that has stated a settled stays busy from it until the next settled
//     of 1 it states, and states one once its answer is shown
// buttons is the pointer's bitset; mods are Shift 1, Control 2, Alt 4, Meta 8.
// x and y are 0 for every kind but wheel.
// The host writes all 72 bytes on every event; a field that does not apply is 0.
//
// A record is 32 bytes, kind a b c:
//   0 hello: a is the event's address, b the turn protocol revision the
//     module's events and records follow, which must be PROTOCOL; any other
//     ends the instance, naming both revisions
//   1 fetch: a, b a path fetched relative to the page; outside 2xx it fails
//   2 draw: a, b instances, b of 72 bytes each: twelve f32, a column-major
//     3x4 transform from the mesh's grid position (its origin plus a vertex's
//     u16s, record 13, an integer below 2^24 so exact in f32, which lets a
//     host fit bounds to the same integers its shader places) to world, then
//     u32s: a held mesh handle, the instance's id, flags (bit 0 every face
//     selected, bit 1 cast-only, bit 2 marker, never both bits 1 and 2, the
//     others 0), the highlight word where the instance's face bits start, or
//     0xFFFFFFFF for none, the colour, its bytes r, g, b (sRGB-encoded) and 0,
//     and one whose low u16 is metallic and high u16 roughness, each 0 to 65535
//     for 0 to 1. An instance's offset plus the words its mesh's faces need
//     (record 13) is at most the highlight's word count, and that sum is the
//     words the instance needs. A cast-only instance casts the ground's shadow
//     (record 17) and is otherwise not drawn: it leaves no colour and no depth,
//     and no pick or occlude's view test sees it; its other fields are checked
//     as any instance's. A marker instance is drawn over the model: after every
//     other instance, depth-tested only against the draw's marker instances,
//     never cut by the section, casting no shadow and hiding nothing from
//     occlude's view test; a pick at its pixels answers it before any instance
//     that is not a marker. Any other instance is drawn and casts. c a
//     column-major f32 4x4 matrix to clip space (x, y in [-1, 1], z in [0, 1],
//     0 nearest). A draw cuts its instances but its marker instances by the
//     section held (record 20). A draw of 0 instances clears, names no handle
//     and needs no words; a draw removes a shown SVG. A host may draw a draw
//     after later records, with the state its record saw, and skip one a later
//     draw follows before it is drawn. A host may draw the last draw's
//     instances again on its own, so records 6 and 14 keep them valid until the
//     next draw
//   3 text: a, b UTF-8 text
//   4 post: span a, b whose first c bytes are the path and the rest the body
//   5 tree: a, b strict UTF-8 JSON of one object {count, first, entries},
//     the slice of a tree the page shows: count, a safe integer of at least
//     0, is the tree's entries as it stands, every open entry's children
//     counted; first, a safe integer of at least 0, the index of entries' first
//     in the tree, with first plus entries' length at most count; entries, in
//     the tree's order, each {key, depth, label} with optional booleans open
//     (absent: the entry has no toggle; true: shown open; false: closed), dim
//     (drawn dimmed, which changes nothing else) and pressed (the selected
//     entry), and no other member. A key is a positive safe integer unique in
//     the record, and an entry sent in two consecutive records keeps its key;
//     a depth is a safe integer of at least 0, 0 at the top level. c is the
//     index of the entry to bring into view, below count, or -1 for none. The
//     module states every open and pressed; the page keeps only its scroll
//   6 highlight: a the address of b u32 words of face bits, c 0: bit i of word
//     w is face 32w + i from an instance's offset. It holds for every later
//     draw; before the first there are 0 words. b is at least the most words
//     an instance of the last draw needs, so a module sends a longer highlight
//     before the draw that needs it and a shorter one after
//   7 request: span a, b of u64 method and path lengths, the method token, the
//     UTF-8 path and the body (none for GET or HEAD); c a positive i64 id
//   8 svg: a, b the image bytes, copied before host.svg runs
//   9 input: a is 0 or 1, disabling or enabling the typed-text field
//   10 rpc: span a, b of a u64 method length, the nonempty UTF-8 method, then
//     the params, UTF-8 JSON text of an object; c a positive i64 id
//   11 after: a ms, at least 0, b a token; one tick after ms
//   12 read: a a file number a file event delivered, b an offset, c a length of
//     at least 1, with b + c at most the file's size; each gets its own chunk
//   13 mesh: a, b a span of a u32 vertex count V, 1 to 65,536, a u32 triangle
//     count T, the mesh's origin as three u32 x, y, z, each at most
//     16,711,680 (2^24 - 65,536) so that it plus a u16 is below 2^24 and
//     exact in f32, V vertices of 12 bytes and T triangles of three u16
//     indices below V, so b is 20 + 12V + 6T. A vertex is four u16, x, y, z
//     on the mesh's grid and its face, then its surface normal as two i16,
//     octahedral: x, y of the unit vector's projection onto the octahedron,
//     folded for z < 0, each in [-1, 1] as the i16 / 32767. The normal is in
//     the grid's space, so the host takes it to world by the inverse
//     transpose of the instance's 3x3 and normalises it, taking the
//     triangle's own normal where the 3x3 is flat and the normal is
//     perpendicular to the grid axis it collapses; how a module quantizes is
//     the module's. A vertex's grid position is the origin plus its x, y, z,
//     added in u32 and taken exactly to f32 once before an instance's
//     transform, so the host and the shader see the same integers, and two
//     meshes that reach one grid position by different origins draw it at
//     the same clip position, bit for bit, under the same transform and
//     matrix. c a handle not held, 1 to 0xFFFFFFFF, as a draw instance's u32
//     names it. Its faces need floor(F / 32) + 1 highlight words, F the
//     highest face of its vertices. The host copies the mesh and holds it by
//     c until an unmesh
//   14 unmesh: a a held handle that no instance of the last draw names, b and c
//     0, so a module draws without a mesh before it unmeshes it; the handle may
//     be used again after
//   15 pick: a x, b y, a pixel of the drawing buffer from its top-left as
//     pointer events give them; c a positive i64 id. It reads the last draw
//     before it in record order, as that draw's instances, meshes, highlight,
//     matrix and section stand: a pick after a draw in the same run reads
//     that draw, and a point the section cuts away is not picked. A
//     pick before any draw, of a draw of 0 instances, or of a pixel outside the
//     buffer answers none. The ground is never picked: a pick on it answers
//     none, as the background does. A pick that fails, the device lost,
//     reaches error as a reply failure does, and sends no event
//   16 occlude: a, b a span of boxes, six f32 each in world space (the lowest
//     x, y, z, then the highest), so b is a multiple of 24; c a positive i64
//     id. It tests each box against the last draw before it in record order:
//     the view test against its matrix, its section and the depth its instances
//     left, and, when it drew a shadow (record 17) and a ground is held, the
//     key test against the rays that draw traced from the ground in view to
//     the key light; else no box passes the key test. One before the first
//     draw is rejected, as no matrix says what is in view. A box passes the
//     view test when any of it in view is not behind that depth (WebGPU
//     occlusion queries: the box's faces drawn writing neither colour nor
//     depth, with depthCompare less-equal where the draw keeps less, so a
//     part flush with a drawn surface passes). A box with corners on both
//     sides of the view's near plane passes the view test: only its faces are
//     drawn, and the plane can cut every face away while its inside is in
//     view. A box whose eight corners the draw's section all cuts away fails
//     the view test; a box the section's plane crosses is tested whole. A box
//     passes the key test when a ray the draw traced from the ground in view
//     to the key's softbox, past every caster, crosses it and the draw's
//     section keeps a corner of it: a box that fails, added to the next
//     draw's casters, leaves that draw's ground as it is.
//     After a draw of 0 instances nothing is drawn, so every box in view passes
//     the view test, and until the next draw after a ground of b 0 every
//     traced ray is clear for the key test; both tests after a resize answer
//     the last draw. The ground leaves no depth, so it hides no box
//   17 ground: a, b a span of 40 bytes, ten f32 in world: nx, ny, nz, d,
//     the plane n·p + d = 0, n its unit normal toward the side that is up,
//     then the studio's right and back, up being n: a turntable sky, the key
//     still the view's, and no shadow. Or 84 bytes, those ten then the key
//     light's fit, eleven f32: M, the rectangle of the casters that shade
//     the ground in view, lowest x, highest x, lowest y, highest y, in key x
//     and y, the light event's tangents laid on the view's axes; C, the
//     catcher's rectangle on the plane, in the same order; T, the casters'
//     greatest height above the plane; and the casters' nearest and farthest
//     key z. M holds a point, and M or the depths have extent. A caster
//     outside M or those depths may cast nothing. Or b 0 for none, the state
//     before the first. c 0. A value not finite is rejected. It holds for
//     every later draw, so a module sends it again before a draw whose matrix,
//     plane or casters differ. A draw, of 0 instances too, draws a shadow while
//     an 84-byte ground is held
//   18 toolbar: a, b strict UTF-8 JSON entries, c 0; it holds until the next,
//     and [] removes it. An entry is {key, label} with optional members: key a
//     non-empty string, unique among the entries; label a non-empty string,
//     every button's tooltip and accessible name and the text shown when the
//     entry has no icon; kind "button" (absent), "item", "range" or "text";
//     group a non-empty string, consecutive entries of one group forming a
//     cluster, which an item needs, as it names the item's menu; pressed a
//     boolean, on a button or item only, which makes a button a toggle; a
//     range's min, max and value, integers with min < max and value within
//     them, all three stated; a text entry's value, a string; shortcut, on a
//     button or item only, the non-empty KeyboardEvent.key a person presses
//     for it, as the key event carries it, unique among the entries, never
//     another entry's key and never the page's own: "?" and "Escape", which
//     its help screen takes, and "Tab", "Enter" and " ", which move focus and
//     press the focused control; and icon, 1 to 2048 bytes of SVG path data
//     for a 24 x 24 box, only MmLlHhVvCcSsQqTtAaZz, digits, . , - + e E and
//     space, so the page sets it as a path's d and inserts no markup. Any
//     other member is rejected. The page draws an icon at 16 CSS px, stroked
//     in currentColor at width 2 with round caps and joins and no fill; an
//     item group's menu button shows its pressed item's icon, else its first
//     item's, with the group as its tooltip. An entry with a shortcut has the
//     tooltip "label (shortcut)"; ? or the page's own help button opens a
//     help screen listing every entry with a shortcut, by group, with its
//     icon, label and shortcut, and Escape or ? closes it. A key the module
//     handles has an entry, so the toolbar is the one list of its shortcuts. A
//     button or item's press is a key event (event 8) of its key, a range's
//     or text's value a set event (event 21); the page never flips pressed
//     or keeps a value, so the module answers each with a new toolbar. A
//     pressed shortcut sends, with the canvas focused, the key event of that
//     key with its modifiers, and elsewhere, but in a text field, as a
//     range's moving key in a range or with Control, Alt or Meta held, the
//     key event of its entry's key with mods 0, so no shortcut is another
//     entry's key
//   19 labels: a, b a span of entries, each three f32 x, y, z in world, the
//     space a draw's matrix takes to clip space, a u32 byte length n, then n
//     bytes of strict UTF-8, the label's text; the span ends where its last
//     entry does. Or b 0 for none, the state before the first. c 0. A
//     coordinate not finite is rejected. It holds for every later draw: the
//     host places each label at its point as the last draw's matrix takes it
//     to the drawing buffer, and only while the point is inside the clip
//     volume and no SVG shows
//   20 section: a, b a span of 20 bytes, four f32 in world, nx, ny, nz, d,
//     each finite and n not zero, then the cap's colour, its bytes r, g, b
//     (sRGB-encoded) and 0. Or b 0 for none, the state before the first. c 0.
//     It holds for every later draw: a draw keeps the points p of its instances
//     where n·p + d >= 0 and cuts the others away, which leave no colour and
//     no depth, so a box behind them passes the view test. A kept fragment
//     whose triangle faces away from the eye, the triangle's own plane
//     oriented by its vertex normal, is painted the cap's colour, unlit; a
//     triangle that takes its own normal (record 13) faces the eye. The
//     ground is not cut, and only the points kept cast the shadow, to within
//     a texel of the shadow map where the plane crosses a caster
//   21 inflate: a, b a span of a u64 limit, then raw deflate bytes; c a
//     positive i64 id. The host expands the bytes as DecompressionStream
//     ("deflate-raw") does, natively and off the module's run, stopping as
//     soon as they pass the limit, and answers one inflated event
//   22 settled: a 0 or 1, c 0 or 1. With a 1 the module states that the
//     last draw or svg before it in record order is settled: the view it
//     shows is at rest until its next draw or svg, a settled of 0 or a
//     scrolled event; one before any draw or svg is rejected. b is then
//     its shown mark, a non-negative integer the module defines for what
//     that settled view shows, 0 when it has none, and c 1 when the view
//     shows a fault the module met for that mark in its place, else 0.
//     With a 0, b 0 and c 0, it states the view busy until a later settled
//     of 1. A host with a screen marks the view at rest, showing that mark
//     and whether it is a fault, once that draw or svg is on screen
// A post or request is answered for every HTTP status. Request, rpc, read,
// pick, occlude and inflate records are tagged. A host that takes tagged records, or
// fetches and posts from a run that throws, provides error(error): the first
// reply failure of a turn reaches it at once, each further one as an
// AggregateError of all of them. An occlude that fails, the device lost,
// sends no event and reaches error as a reply failure does.
// The module maps clip space to pixels as x = (ndc.x + 1) * width / 2 and
// y = (1 - ndc.y) * height / 2, origin top-left.
//
// The module imports nothing. A turn writes one event at the address the
// module named in hello, calls run() and handles the records the run left in
// [out-base, out-base + out-len), in order. The first run has no event: the
// module's event block is zero, which reads as start. Fetch, post, request,
// rpc, read, pick, occlude and inflate records are requests: as the records are read,
// each is decoded and each body copied, since later runs rewrite the storage
// they name and growth detaches it, and a pick is made as it is read, so no
// later record changes what it reads. An occlude starts as it is read, so its
// GPU work is queued before any later record's. Once the run's other records
// are handled, the other tagged requests from that run start independently;
// legacy fetches and posts still wait in order, including the requests made by
// their replies. An answer is copied into pages reserved through the module,
// and the module runs again with an event naming them.
// Reserve, copy and run are one synchronous stretch: the module imports nothing,
// so no other turn runs between them, and host.size() is the only call there.
// Runs are synchronous and never overlap, but other turns
// run while a request waits. A run that
// traps ends the instance, as end() does: nothing runs, and memory does not
// grow, after it. A trap the module recorded a fault kind for names the kind
// and fault-addr. A run's error text comes first in a trap's or a throw's
// Error, above the fault or throw <code>, and otherwise goes to console.error.
//
// Every field is an i64, little-endian, and a BigInt here. Growth detaches the
// old ArrayBuffer, so every view is taken from memory.buffer where it is used:
// https://www.w3.org/TR/wasm-js-api-2/#memories

const EVENT_CELLS = 9;
const EVENT_BYTES = 8n * BigInt(EVENT_CELLS);
const RECORD_BYTES = 32;
const MATRIX_BYTES = 64n; // 16 f32, column-major
const INSTANCE_BYTES = 72;
const NO_OFFSET = 0xFFFFFFFF; // an instance that reads no highlight words
const MAX_HANDLE = 0xFFFFFFFFn; // a draw instance's u32 names a mesh handle
const MAX_VERTICES = 65536; // a mesh's u16 indices name at most this many
const MAX_ORIGIN = 0xFF0000; // a mesh origin plus a u16 is exact in f32
const MESH_HEAD = 20; // a mesh's counts and origin, in bytes
const MAX_KEY = BigInt(Number.MAX_SAFE_INTEGER);
// A tree record's members, then an entry's: TREE_NEEDS are required,
// TREE_FLAGS optional booleans.
const TREE_RECORD = ["count", "first", "entries"];
const TREE_NEEDS = ["key", "depth", "label"];
const TREE_FLAGS = ["open", "dim", "pressed"];
const TREE_MEMBERS = new Set([...TREE_NEEDS, ...TREE_FLAGS]);
// A control's act, as event control's b.
const ACTS = new Map([["select", 0n], ["open", 1n], ["close", 2n]]);

// Events; start, kind 0, is the zero event block the first run reads.
const BYTES = 1n;
const POINTER = 2n;
const ANSWERED = 3n;
const TYPED = 4n;
const MOVED = 5n;
const RELEASED = 6n;
const WHEEL = 7n;
const KEY = 8n;
const RESIZE = 9n;
const CONTROL = 10n;
const LOAD = 11n;
const FOCUS = 12n;
const HIGHLIGHT_EVENT = 13n; // HIGHLIGHT names the record
const NOTIFIED = 14n;
const TICK = 15n;
const FILE = 16n;
const CHUNK = 17n;
const PICKED = 18n;
const OCCLUDED = 19n;
const LIGHT = 20n;
const SET = 21n;
const INFLATED = 22n;
const SCROLLED = 23n;
const LIGHT_VALUES = 12; // the light event's f32s
const ID_BYTES = 16;

const PROTOCOL = 12n;

// Records.
const HELLO = 0n;
const FETCH = 1n;
const DRAW = 2n;
const TEXT = 3n;
const POST = 4n;
const TREE = 5n;
const HIGHLIGHT = 6n;
const REQUEST = 7n;
const SVG = 8n;
const INPUT = 9n;
const RPC = 10n;
const AFTER = 11n;
const READ = 12n;
const MESH = 13n;
const UNMESH = 14n;
const PICK = 15n;
const OCCLUDE = 16n;
const GROUND = 17n;
const TOOLBAR = 18n;
const LABELS = 19n;
const SECTION = 20n;
const INFLATE = 21n;
const SETTLED = 22n;
const TAGGED = new Set([REQUEST, RPC, READ, PICK, OCCLUDE, INFLATE]);
const BOX_BYTES = 24n; // an occlude's box: six f32
const GROUND_BYTES = 40n; // a ground's plane and studio axes: ten f32
const FIT_BYTES = 84n; // a ground with the key light's fit: 21 f32
const SECTION_BYTES = 20n; // a section's plane, four f32, and colour, four bytes
const CAST_ONLY = 2; // a draw instance's flags bit 1
const MARKER = 4; // a draw instance's flags bit 2
// Raw deflate goes to DecompressionStream this many bytes at a time: it
// expands a whole chunk, up to about 1032 times its size, before a read can
// cancel it.
const INFLATE_SLICE = 16384;
// The members a toolbar entry of each kind may state.
const TOOLBAR_MEMBERS = new Map([
  ["button", new Set(["key", "label", "kind", "group", "pressed", "icon", "shortcut"])],
  ["item", new Set(["key", "label", "kind", "group", "pressed", "icon", "shortcut"])],
  ["range", new Set(["key", "label", "kind", "group", "min", "max", "value", "icon"])],
  ["text", new Set(["key", "label", "kind", "group", "value", "icon"])],
]);
const MAX_ICON = 2048; // a toolbar icon's bytes, all ASCII
const ICON_DATA = /^[MmLlHhVvCcSsQqTtAaZz0-9.,+eE -]*$/; // SVG path data
// The page's own keys: its help screen's, and those that move focus and press
// the focused control.
const PAGE_KEYS = new Set(["?", "Escape", "Tab", "Enter", " "]);
const LABEL_HEAD = 16; // a label's x, y, z and text length, before its text

const utf8 = new TextDecoder("utf-8", { fatal: true });
// A request's leading BOM bytes are content, including at the start of a path.
const requestUtf8 = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });
const encoder = new TextEncoder();
// Error text decodes a malformed byte as U+FFFD: a diagnostic never fails on
// its own content.
const lenient = new TextDecoder();

// A record's bytes as strict UTF-8 JSON, its value for the caller to check.
// Each rejection names the record: "<record> UTF-8 is invalid" or "<record>
// JSON is invalid".
function jsonValue(record, bytes) {
  let source;
  try {
    source = utf8.decode(bytes);
  } catch (e) {
    throw new Error(`${record} UTF-8 is invalid`, { cause: e });
  }
  try {
    return JSON.parse(source);
  } catch (e) {
    throw new Error(`${record} JSON is invalid`, { cause: e });
  }
}

// A request field's bytes as strict UTF-8 text, leading BOM bytes kept. A
// rejection names the field as jsonValue names a record: "<field> UTF-8 is
// invalid".
function requestText(field, bytes) {
  try {
    return requestUtf8.decode(bytes);
  } catch (e) {
    throw new Error(`${field} UTF-8 is invalid`, { cause: e });
  }
}

// A record's bytes as strict UTF-8 text, a leading BOM dropped as utf8 drops
// it. A rejection names the record as jsonValue does: "<record> UTF-8 is
// invalid".
function recordText(record, bytes) {
  try {
    return utf8.decode(bytes);
  } catch (e) {
    throw new Error(`${record} UTF-8 is invalid`, { cause: e });
  }
}

// A record's JSON value by jsonValue, which must be an array: else "<record>
// JSON must be an array". Its entries are for the caller to check.
function jsonEntries(record, bytes) {
  const entries = jsonValue(record, bytes);
  if (!Array.isArray(entries)) throw new Error(`${record} JSON must be an array`);
  return entries;
}

function joinLines(a, b) {
  return a.endsWith("\n") ? a + b : `${a}\n${b}`;
}

// An rpc response's JSON text as its status, 1 for a result and 2 for an
// error, and that member's value; any other text throws.
function outcome(text) {
  const response = JSON.parse(text);
  const keys = response !== null && typeof response === "object" && !Array.isArray(response) ?
    Object.keys(response) : [];
  if (keys.length === 1 && keys[0] === "result") return [1n, response.result];
  if (keys.length === 1 && keys[0] === "error") return [2n, response.error];
  throw new TypeError("an rpc response must be {\"result\":…} or {\"error\":…}");
}

// Inflate id's raw deflate bytes expanded, as the pieces the stream gave;
// rejected, the stream cancelled, as soon as they pass limit bytes.
async function expand(bytes, limit, id) {
  let at = 0;
  const input = new ReadableStream({
    pull(c) {
      if (at < bytes.length) c.enqueue(bytes.subarray(at, at += INFLATE_SLICE));
      else c.close();
    },
  }, { highWaterMark: 0 });
  const reader = input.pipeThrough(new DecompressionStream("deflate-raw")).getReader();
  const pieces = [];
  let size = 0n;
  for (;;) {
    const { done, value } = await reader.read();
    if (done) return pieces;
    size += BigInt(value.byteLength);
    if (size > limit) {
      await reader.cancel();
      throw new RangeError(`inflate ${id} expands past its limit of ${limit} bytes`);
    }
    pieces.push(value);
  }
}

export class Module {
  // host: hello(), fetch(path) -> Promise<Uint8Array>, post(path, body) ->
  // Promise<{ status, bytes }>, request(method, path, body, id) -> the same;
  // id is an optional diagnostic argument for the CLI.
  // rpc(method, params, id) -> Promise of { text, binary }: text the
  // response's JSON text, {"result":…} or {"error":…}, and binary an array of
  // byte pieces, each an ArrayBuffer or a Uint8Array, whose bytes follow the
  // JSON in the module's delivery, [] when there are none; params is the
  // record's JSON text.
  // after(ms, token) runs tick(token) once ms have passed. read(file, offset,
  // length) -> Promise<Uint8Array> of the numbered file's bytes.
  // pick(x, y, id) -> Promise of [instance, face, depthBits], numbers as
  // event picked's a, b and c, called as the record is read; id is as
  // request's. occlude(boxes, id) with a copied Float32Array ->
  // Promise<Uint8Array> of a byte per box, called as the record is read; id
  // is as request's. Also
  // mesh(handle, vertexCount, triangleCount, origin, vertices, triangles),
  // origin the record's three u32s as numbers, with copied Uint16Arrays,
  // unmesh(handle), draw(instances, count, matrix) with the instances'
  // bytes copied, highlight(words) with a copied Uint32Array,
  // ground(fit) with a copied Float32Array of 10 or 21, or ground(null) for
  // none, labels(entries) with an array of {x, y, z, text}, the record's
  // entries decoded, [] for none, section(plane, colour) with a copied
  // Float32Array of 4 and a Uint8Array of the colour's r, g and b, or
  // section(null) for none,
  // text(string), tree(tree, reveal) with the record's checked object and c
  // as a number, toolbar(entries), svg(copiedBytes),
  // input(enabled), settled(rest, mark, fault) for a settled record, rest
  // true for a 1, mark its b, a bigint, and fault true for a c of 1,
  // size() -> [width, height] of the drawing buffer, and ratio() -> device
  // pixels per CSS pixel in thousandths, an integer of at least 1; 1000 for a
  // host with no screen.
  static async load(bytes, host) {
    const { instance } = await WebAssembly.instantiate(bytes);
    return new Module(instance.exports, host);
  }

  constructor(exports, host) {
    this.x = exports;
    this.host = host;
    this.event = null; // the address hello named
    this.ended = null; // why the instance ended: a trap, a hello of another revision, or end()
    this.meshes = new Map(); // a held mesh handle -> the words its faces need
    this.words = 0; // the last highlight's word count, 0 before the first
    this.drawn = new Set(); // the handles the last draw's instances name
    this.need = 0; // the most words an instance of the last draw needs
    this.drew = false; // whether a draw record was handled, which occlude needs
    this.shown = false; // whether a draw or svg record was handled, which a settled of 1 needs
    this.files = new Map(); // a delivered file number -> its size, for reads
    this.inflating = new Set(); // each inflate's expansion until it settles
  }

  // The first turn.
  start() {
    return this.turn(null);
  }

  // Turns for a pointer pressed, moved and released at x, y in the drawing
  // buffer's pixels.
  pointer(x, y, buttons, mods) {
    return this.turn([POINTER, x, y, ...this.host.size(), buttons, mods]);
  }

  moved(x, y, buttons, mods) {
    return this.turn([MOVED, x, y, ...this.host.size(), buttons, mods]);
  }

  released(x, y, buttons, mods) {
    return this.turn([RELEASED, x, y, ...this.host.size(), buttons, mods]);
  }

  // A wheel's deltas, turned with the pointer at x, y in the drawing buffer's
  // pixels.
  wheel(dx, dy, x, y, mods) {
    return this.turn([WHEEL, dx, dy, ...this.host.size(), 0, mods, x, y]);
  }

  async key(text, mods) {
    const bytes = encoder.encode(text);
    await this.turn([KEY, this.place(bytes), bytes.length, ...this.host.size(), 0, mods]);
  }

  resize() {
    return this.turn([RESIZE, this.host.ratio(), 0, ...this.host.size(), 0, 0]);
  }

  // The light's turn, values twelve f32 as the light event carries them.
  async light(values) {
    if (!(values instanceof Float32Array) || values.length !== LIGHT_VALUES)
      throw new TypeError(`a light is a Float32Array of ${LIGHT_VALUES}`);
    const bytes = new Uint8Array(values.buffer, values.byteOffset, values.byteLength);
    await this.turn([LIGHT, this.place(bytes), bytes.length, ...this.host.size(), 0, 0]);
  }

  // A toolbar range's or text entry's value, its key and text (event set).
  async set(key, text) {
    if (typeof key !== "string" || typeof text !== "string")
      throw new TypeError("a set's key and text must be strings");
    const name = encoder.encode(key);
    const value = encoder.encode(text);
    const bytes = new Uint8Array(8 + name.length + value.length);
    new DataView(bytes.buffer).setBigUint64(0, BigInt(name.length), true);
    bytes.set(name, 8);
    bytes.set(value, 8 + name.length);
    await this.turn([SET, this.place(bytes), bytes.length, ...this.host.size(), 0, 0]);
  }

  // A tree entry's key and act, "select", "open" or "close" (event control).
  control(key, act) {
    const id = BigInt(key);
    if (id <= 0n || id > MAX_KEY) throw new RangeError(`control key ${id} is not a positive safe integer`);
    if (!ACTS.has(act))
      throw new TypeError(`control act ${act} is not "select", "open" or "close"`);
    return this.turn([CONTROL, id, ACTS.get(act), ...this.host.size(), 0, 0]);
  }

  // The tree entries the page shows with its margin, the first's index and
  // their count (event scrolled).
  scrolled(first, count) {
    const [a, b] = [BigInt(first), BigInt(count)];
    if (a < 0n || a > MAX_KEY || b < 0n || b > MAX_KEY)
      throw new RangeError(`scrolled ${a}, ${b} are not safe integers of at least 0`);
    return this.turn([SCROLLED, a, b, ...this.host.size(), 0, 0]);
  }

  // A turn for a scene's bytes.
  async load(scene) {
    await this.turn([LOAD, this.place(scene), scene.length, ...this.host.size(), 0, 0]);
  }

  // Turns for packed 16-byte identities to focus or highlight; none clears.
  focus(ids) {
    return this.identities(FOCUS, ids);
  }

  highlight(ids) {
    return this.identities(HIGHLIGHT_EVENT, ids);
  }

  async identities(kind, ids) {
    if (ids.length % ID_BYTES !== 0)
      throw new RangeError(`${ids.length} bytes are not whole ${ID_BYTES}-byte identities`);
    await this.turn([kind, this.place(ids), ids.length, ...this.host.size(), 0, 0]);
  }

  // A turn for typed text, its UTF-8 bytes.
  async typed(text) {
    const bytes = encoder.encode(text);
    await this.turn([TYPED, this.place(bytes), bytes.length, ...this.host.size(), 0, 0]);
  }

  // A turn for a host notification: its method and its params JSON text.
  async notified(method, params) {
    const name = encoder.encode(method);
    const text = encoder.encode(params);
    const bytes = new Uint8Array(8 + name.length + text.length);
    new DataView(bytes.buffer).setBigUint64(0, BigInt(name.length), true);
    bytes.set(name, 8);
    bytes.set(text, 8 + name.length);
    await this.turn([NOTIFIED, this.place(bytes), bytes.length, ...this.host.size(), 0, 0]);
  }

  // The turn an after record's ms asked for.
  tick(token) {
    return this.turn([TICK, token, 0, ...this.host.size(), 0, 0]);
  }

  // A turn for a file the host numbered; read records may then name it.
  async file(name, size, number) {
    const n = BigInt(number);
    if (n <= 0n) throw new RangeError(`a file number must be positive, got ${n}`);
    const bytes = encoder.encode(name);
    this.files.set(n, BigInt(size));
    await this.turn([FILE, this.place(bytes), bytes.length, size, n, 0, 0]);
  }

  // The event's run, which starts each pick and occlude as it reads it, then
  // the run's other requests. All tagged requests start independently; legacy
  // requests keep their order and wait for their own recursive replies. A
  // run's throw is passed on at once: its requests go on, and a legacy request
  // that fails later reports to host.error.
  async turn(event) {
    const [requests, thrown] = this.run(event);
    if (requests.some((request) => TAGGED.has(request.kind)) && typeof this.host.error !== "function")
      throw new TypeError("host.error(error) is required for tagged replies");
    const errors = [];
    const report = (error) => {
      errors.push(error);
      this.host.error(errors.length === 1 ? error :
        new AggregateError([...errors], errors.map(String).join("; ")));
    };
    const tagged = requests.filter((request) => TAGGED.has(request.kind))
      .map((request) => this.answer(request).catch(report));
    const legacy = (async () => {
      for (const request of requests)
        if (!TAGGED.has(request.kind)) await this.answer(request);
    })();
    if (thrown) {
      legacy.catch((error) => {
        if (typeof this.host.error !== "function") throw error;
        report(error);
      });
      throw thrown;
    }
    await Promise.all([...tagged, legacy]);
  }

  async answer({ kind, path, body, method, params, id, file, offset, length, count, started, limit }) {
    if (kind === FETCH) {
      const bytes = await this.host.fetch(path);
      await this.turn([BYTES, this.place(bytes), bytes.length, ...this.host.size(), 0, 0]);
    } else if (kind === REQUEST) {
      let response;
      try {
        response = await this.host.request(method, path, body, id);
      } catch (error) {
        response = { status: 0, bytes: encoder.encode(String(error)) };
      }
      const { status, bytes } = response;
      await this.turn([ANSWERED, this.place(bytes), bytes.length, status, id, ...this.host.size()]);
    } else if (kind === RPC) {
      let status, value, binary = [];
      try {
        const answer = await this.host.rpc(method, params, id);
        [status, value] = outcome(answer.text);
        binary = answer.binary;
      } catch (error) {
        [status, value] = [0n, String(error)];
      }
      const json = encoder.encode(status === 0n ? value : JSON.stringify(value));
      const head = new Uint8Array(8);
      new DataView(head.buffer).setBigUint64(0, BigInt(json.length), true);
      const pieces = [head, json, ...binary];
      const size = pieces.reduce((n, piece) => n + piece.byteLength, 0);
      await this.turn([ANSWERED, this.place(...pieces), size, status, id, ...this.host.size()]);
    } else if (kind === READ) {
      let read, bytes;
      try {
        bytes = await this.host.read(file, offset, length);
        if (BigInt(bytes.length) !== length)
          throw new RangeError(`file ${file} gave ${bytes.length} bytes at ${offset}, not ${length}`);
        read = 1n;
      } catch (error) {
        [read, bytes] = [0n, encoder.encode(String(error))];
      }
      await this.turn([CHUNK, this.place(bytes), bytes.length, file, offset, read, 0]);
    } else if (kind === PICK) {
      const [instance, face, depth] = await started;
      await this.turn([PICKED, instance, face, depth, id, ...this.host.size()]);
    } else if (kind === OCCLUDE) {
      const bytes = await started;
      if (bytes.length !== count)
        throw new RangeError(`occlude ${id} gave ${bytes.length} bytes for ${count} boxes`);
      await this.turn([OCCLUDED, this.place(bytes), bytes.length, 0, id, ...this.host.size()]);
    } else if (kind === INFLATE) {
      let done, pieces;
      const expanding = expand(body, limit, id);
      this.inflating.add(expanding);
      try {
        pieces = await expanding;
        done = 1n;
      } catch (error) {
        [done, pieces] = [0n, [encoder.encode(String(error))]];
      } finally {
        this.inflating.delete(expanding);
      }
      const size = pieces.reduce((n, piece) => n + piece.byteLength, 0);
      await this.turn([INFLATED, this.place(...pieces), size, id, 0, done, 0]);
    } else {
      const { status, bytes } = await this.host.post(path, body);
      await this.turn([ANSWERED, this.place(bytes), bytes.length, status, 0, 0, 0]);
    }
  }

  // Ends the instance for its host: a reply that arrives later is rejected.
  end() {
    this.ended ??= "the host ended the module";
  }

  // Rejects the instance a trap, a hello of another revision or end() ended.
  live() {
    if (this.ended) throw new Error(this.ended);
  }

  // Writes the event and runs the module; handles the records but the
  // requests, starting each pick and occlude as it is read, and answers
  // [requests, the run's throw or null]. A run that throws has still made its
  // records: the module waits on every request it wrote. The host's record
  // callbacks run while the records are read out of the module's memory, so
  // a host starts no turn inside one: a turn there would run the module over
  // the records still being read. A page that answers a record with an
  // event, such as a tree's scrolled, sends it from a microtask or a DOM
  // event.
  run(event) {
    this.live();
    if (event) this.write(event);
    let status;
    try {
      status = this.x.run();
    } catch (e) {
      const fault = this.fault(e);
      this.ended = `the module trapped and has ended: ${fault}`;
      const text = this.stderr();
      const error = text ? new Error(joinLines(text, fault.message), { cause: e }) : fault;
      this.ended = `the module trapped and has ended: ${error}`;
      throw error;
    }
    const thrown = status !== 0 ? `throw ${this.x["throw-code"]()}` : null;
    const requests = [];
    try {
      for (const [kind, a, b, c] of this.records()) {
        if (kind === FETCH) requests.push({ kind, path: recordText("fetch path", this.span(a, b)) });
        else if (kind === POST) requests.push(this.post(a, b, c));
        else if (kind === REQUEST) requests.push(this.request(a, b, c));
        else if (kind === RPC) requests.push(this.rpc(a, b, c));
        else if (kind === READ) requests.push(this.read(a, b, c));
        else if (kind === PICK) requests.push(this.pick(a, b, c));
        else if (kind === OCCLUDE) requests.push(this.occlude(a, b, c));
        else if (kind === INFLATE) requests.push(this.inflate(a, b, c));
        else this.record(kind, a, b, c);
      }
    } catch (e) {
      // A request started as it is read holds its promise in started; no
      // turn answers these, so its failure goes to host.error, not unhandled.
      for (const { started } of requests)
        started?.catch((error) => this.host.error(error));
      throw e;
    }
    const text = this.stderr();
    if (!thrown) {
      if (text) console.error(text);
      return [requests, null];
    }
    return [requests, new Error(text ? joinLines(text, thrown) : thrown)];
  }

  // The error a trap e ends the run with: e, or one naming the fault kind and
  // address the module recorded, e its cause.
  fault(e) {
    const kind = this.x["fault-kind"]();
    if (kind === 0) return e;
    return new Error(`fault kind ${kind} at ${this.x["fault-addr"]()}`, { cause: e });
  }

  // Memory's bytes [a, a + n), rejected unless they lie inside it.
  span(a, n) {
    const size = BigInt(this.x.memory.buffer.byteLength);
    if (a < 0n || n < 0n || a + n > size)
      throw new RangeError(`bytes [${a}, ${a + n}) lie outside the module's ${size} bytes of memory`);
    return new Uint8Array(this.x.memory.buffer, Number(a), Number(n));
  }

  // A post's path, the first c of its span's b bytes, and a copy of the rest,
  // its body.
  post(a, b, c) {
    if (c < 0n || c > b) throw new RangeError(`a post's path of ${c} bytes in its span of ${b}`);
    const s = this.span(a, b);
    return { kind: POST, path: recordText("post path", s.subarray(0, Number(c))), body: s.slice(Number(c)) };
  }

  // A tagged HTTP request. The 16-byte header gives unsigned byte lengths;
  // compare them as BigInts before narrowing to offsets in the checked span.
  request(a, b, id) {
    if (id <= 0n) throw new RangeError(`a request needs a positive request ID, got ${id}`);
    const s = this.span(a, b);
    if (b < 16n) throw new RangeError(`request header needs 16 bytes, got ${b}`);
    const v = new DataView(s.buffer, s.byteOffset, s.byteLength);
    const methodLen = v.getBigUint64(0, true);
    const pathLen = v.getBigUint64(8, true);
    if (methodLen === 0n || methodLen > b - 16n || pathLen > b - 16n - methodLen)
      throw new RangeError(`request lengths ${methodLen} and ${pathLen} exceed span ${b}`);
    if (pathLen === 0n) throw new RangeError("request needs a nonempty path");
    const methodEnd = 16 + Number(methodLen);
    const pathEnd = methodEnd + Number(pathLen);
    const method = requestText("request method", s.subarray(16, methodEnd));
    if (!/^[!#$%&'*+.^_`|~0-9A-Za-z-]+$/.test(method))
      throw new Error("request method is not an HTTP method token");
    const path = requestText("request path", s.subarray(methodEnd, pathEnd));
    const body = s.slice(pathEnd);
    if ((method.toUpperCase() === "GET" || method.toUpperCase() === "HEAD") && body.length)
      throw new TypeError(`${method} ${path}: a request body is not allowed`);
    return { kind: REQUEST, method, path, body, id };
  }

  // A tagged JSON-RPC request: the u64 method length, the method, then the
  // params, whose JSON value must be an object.
  rpc(a, b, id) {
    if (id <= 0n) throw new RangeError(`an rpc needs a positive id, got ${id}`);
    const s = this.span(a, b);
    if (b < 8n) throw new RangeError(`an rpc's method length needs 8 bytes, got ${b}`);
    const methodLen = new DataView(s.buffer, s.byteOffset, s.byteLength).getBigUint64(0, true);
    if (methodLen === 0n || methodLen > b - 8n)
      throw new RangeError(`an rpc's method of ${methodLen} bytes in its span of ${b}`);
    const methodEnd = 8 + Number(methodLen);
    const method = requestText("rpc method", s.subarray(8, methodEnd));
    const params = requestText("rpc params", s.subarray(methodEnd));
    let value;
    try {
      value = JSON.parse(params);
    } catch (e) {
      throw new Error("rpc params JSON is invalid", { cause: e });
    }
    if (value === null || typeof value !== "object" || Array.isArray(value))
      throw new Error("rpc params JSON must be an object");
    return { kind: RPC, method, params, id };
  }

  // A tagged read of a delivered file's bytes [offset, offset + length).
  read(file, offset, length) {
    const size = this.files.get(file);
    if (size === undefined) throw new RangeError(`a read of file ${file}, which no file event delivered`);
    if (length < 1n || offset < 0n || offset + length > size)
      throw new RangeError(`a read of ${length} bytes at ${offset} outside file ${file}'s ${size}`);
    return { kind: READ, file, offset, length };
  }

  // A tagged pick of pixel x, y, made at once.
  pick(x, y, id) {
    if (id <= 0n) throw new RangeError(`a pick needs a positive id, got ${id}`);
    if (typeof this.host.error !== "function")
      throw new TypeError("host.error(error) is required for a pick's failure");
    return { kind: PICK, id, started: this.host.pick(x, y, id) };
  }

  // A tagged occlude of b / 24 boxes, copied and handed to the host at once.
  occlude(a, b, id) {
    if (b < 0n || b % BOX_BYTES !== 0n)
      throw new RangeError(`an occlude of ${b} bytes, not whole ${BOX_BYTES}-byte boxes`);
    if (id <= 0n) throw new RangeError(`an occlude needs a positive id, got ${id}`);
    if (!this.drew) throw new RangeError(`occlude ${id} before any draw`);
    if (typeof this.host.error !== "function")
      throw new TypeError("host.error(error) is required for an occlude's failure");
    const boxes = new Float32Array(this.span(a, b).slice().buffer);
    const count = boxes.length / 6;
    return { kind: OCCLUDE, id, count, started: this.host.occlude(boxes, id) };
  }

  // A tagged inflate: the u64 limit, then a copy of the raw deflate bytes.
  inflate(a, b, id) {
    if (id <= 0n) throw new RangeError(`an inflate needs a positive id, got ${id}`);
    const s = this.span(a, b);
    if (b < 8n) throw new RangeError(`an inflate's limit needs 8 bytes, got ${b}`);
    const limit = new DataView(s.buffer, s.byteOffset, s.byteLength).getBigUint64(0, true);
    return { kind: INFLATE, id, limit, body: s.slice(8) };
  }

  // Writes the event's cells, 0 in each one past those it gives.
  write(event) {
    if (this.event === null) throw new Error("an event before the module's hello");
    if (event.length > EVENT_CELLS)
      throw new Error(`an event has ${event.length} fields, at most ${EVENT_CELLS}`);
    const s = this.span(this.event, EVENT_BYTES);
    const v = new DataView(s.buffer, s.byteOffset, s.byteLength);
    for (let i = 0; i < EVENT_CELLS; i++) v.setBigInt64(8 * i, BigInt(event[i] ?? 0), true);
  }

  // The run's error text, [err-base, err-base + err-len), empty when it has none.
  // A module of another revision may lack err-len: a first run is read before
  // its hello's revision is checked.
  stderr() {
    if (!this.x["err-len"]) return "";
    const len = BigInt(this.x["err-len"]() >>> 0);
    if (len === 0n) return "";
    return lenient.decode(this.span(BigInt(this.x["err-base"]() >>> 0), len));
  }

  // The run's records, each read whole before any is handled.
  records() {
    const base = BigInt(this.x["out-base"]() >>> 0);
    const len = BigInt(this.x["out-len"]() >>> 0);
    if (len % BigInt(RECORD_BYTES) !== 0n) throw new Error(`out-len ${len} is not whole records`);
    const s = this.span(base, len);
    const v = new DataView(s.buffer, s.byteOffset, s.byteLength);
    const out = [];
    for (let at = 0; at < s.byteLength; at += RECORD_BYTES)
      out.push([0, 8, 16, 24].map((k) => v.getBigInt64(at + k, true)));
    return out;
  }

  // Every record but a request, an rpc, a read, a pick, an occlude or an inflate.
  record(kind, a, b, c) {
    switch (kind) {
      case HELLO:
        if (b !== PROTOCOL) {
          this.ended = `the module follows turn protocol ${b} and this host turn protocol ${PROTOCOL}`;
          throw new Error(this.ended);
        }
        this.event = a;
        this.host.hello();
        return;
      case DRAW:
        this.draw(a, b, c);
        return;
      case TEXT:
        this.host.text(recordText("text", this.span(a, b)));
        return;
      case TREE:
        this.tree(a, b, c);
        return;
      case TOOLBAR:
        this.toolbar(a, b, c);
        return;
      case HIGHLIGHT:
        this.faces(a, b, c);
        return;
      case MESH:
        this.mesh(a, b, c);
        return;
      case UNMESH:
        this.unmesh(a, b, c);
        return;
      case GROUND:
        this.ground(a, b, c);
        return;
      case LABELS:
        this.labels(a, b, c);
        return;
      case SECTION:
        this.section(a, b, c);
        return;
      case SVG:
        if (c !== 0n) throw new Error("svg c must be zero");
        if (b <= 0n) throw new RangeError("svg needs a positive byte length");
        this.host.svg(this.span(a, b).slice());
        this.shown = true;
        return;
      case INPUT:
        if (b !== 0n || c !== 0n) throw new Error("input b and c must be zero");
        if (a !== 0n && a !== 1n) throw new Error("input a must be 0 or 1");
        this.host.input(a === 1n);
        return;
      case AFTER:
        if (a < 0n) throw new RangeError(`an after of ${a} ms`);
        this.host.after(a, b);
        return;
      case SETTLED:
        this.settled(a, b, c);
        return;
      default:
        throw new Error(`a record of kind ${kind}, which names no record`);
    }
  }

  // A settled of 1, the last draw or svg settled with its shown mark b, a
  // fault in its place when c is 1, or of 0, the view busy.
  settled(a, b, c) {
    if (a !== 0n && a !== 1n) throw new Error("settled a must be 0 or 1");
    if (c !== 0n && c !== 1n) throw new Error("settled c must be 0 or 1");
    if (a === 0n && b !== 0n) throw new Error("settled b must be zero when a is 0");
    if (a === 0n && c !== 0n) throw new Error("settled c must be zero when a is 0");
    if (b < 0n) throw new RangeError(`a settled shown mark of ${b}, which must not be negative`);
    if (a === 1n && !this.shown) throw new RangeError("settled before any draw or svg");
    this.host.settled(a === 1n, b, c === 1n);
  }

  // A tree's object, decoded by jsonValue, checked member by member and entry
  // by entry, passed on whole with c, the index to bring into view.
  tree(a, b, c) {
    const tree = jsonValue("tree", this.span(a, b));
    if (tree === null || typeof tree !== "object" || Array.isArray(tree) ||
        !TREE_RECORD.every((name) => Object.hasOwn(tree, name)) ||
        Object.keys(tree).length !== TREE_RECORD.length)
      throw new Error("tree JSON must be an object of count, first and entries");
    const { count, first, entries } = tree;
    if (!Number.isSafeInteger(count) || count < 0 || !Number.isSafeInteger(first) || first < 0)
      throw new Error("tree count and first must be safe integers of at least 0");
    if (!Array.isArray(entries)) throw new Error("tree entries must be an array");
    if (first + entries.length > count)
      throw new Error(`tree entries ${first} to ${first + entries.length} pass its count ${count}`);
    const keys = new Set();
    for (const entry of entries) {
      if (entry === null || typeof entry !== "object" || Array.isArray(entry) ||
          !TREE_NEEDS.every((name) => Object.hasOwn(entry, name)) ||
          !Object.keys(entry).every((name) => TREE_MEMBERS.has(name)) ||
          !Number.isSafeInteger(entry.key) || entry.key <= 0 ||
          !Number.isSafeInteger(entry.depth) || entry.depth < 0 ||
          typeof entry.label !== "string")
        throw new Error("tree entry must have a positive safe key, a safe depth of at least 0 and a string label");
      for (const name of TREE_FLAGS)
        if (Object.hasOwn(entry, name) && typeof entry[name] !== "boolean")
          throw new Error(`tree entry ${entry.key} ${name} must be a boolean`);
      if (keys.has(entry.key)) throw new Error(`duplicate tree key ${entry.key}`);
      keys.add(entry.key);
    }
    if (c < -1n || c >= BigInt(count))
      throw new Error(`tree reveal index ${c} is not -1 or below its count ${count}`);
    this.host.tree(tree, Number(c));
  }

  // A toolbar's entries, decoded by jsonEntries, checked member by member,
  // passed on whole.
  toolbar(a, b, c) {
    if (c !== 0n) throw new Error("toolbar c must be zero");
    const entries = jsonEntries("toolbar", this.span(a, b));
    const keys = new Set();
    const shortcuts = new Set();
    for (const entry of entries) {
      if (entry === null || typeof entry !== "object" || Array.isArray(entry))
        throw new Error("a toolbar entry must be an object");
      const { key, label, group, pressed, icon } = entry;
      if (typeof key !== "string" || key === "")
        throw new Error("a toolbar entry's key must be a non-empty string");
      if (keys.has(key)) throw new Error(`duplicate toolbar key ${JSON.stringify(key)}`);
      keys.add(key);
      const at = `toolbar entry ${JSON.stringify(key)}`;
      if (typeof label !== "string") throw new Error(`${at}'s label must be a string`);
      if (label === "") throw new Error(`${at}'s label must not be empty`);
      const kind = "kind" in entry ? entry.kind : "button";
      const members = TOOLBAR_MEMBERS.get(kind);
      if (members === undefined)
        throw new Error(`${at}'s kind must be "button", "item", "range" or "text"`);
      for (const member of Object.keys(entry))
        if (!members.has(member))
          throw new Error(`${at} states ${member}, which a ${kind} does not take`);
      if ("group" in entry && typeof group !== "string")
        throw new Error(`${at}'s group must be a string`);
      if (group === "") throw new Error(`${at}'s group must not be empty`);
      if (kind === "item" && !("group" in entry))
        throw new Error(`${at} is an item, which needs a group to name its menu`);
      if ("pressed" in entry && typeof pressed !== "boolean")
        throw new Error(`${at}'s pressed must be a boolean`);
      if (kind === "range") {
        const { min, max, value } = entry;
        if (![min, max, value].every(Number.isSafeInteger))
          throw new Error(`${at}'s min, max and value must be safe integers`);
        if (min >= max) throw new Error(`${at}'s min ${min} is not below its max ${max}`);
        if (value < min || value > max)
          throw new Error(`${at}'s value ${value} is not within ${min} to ${max}`);
      }
      if (kind === "text" && "value" in entry && typeof entry.value !== "string")
        throw new Error(`${at}'s value must be a string`);
      if ("shortcut" in entry) {
        const { shortcut } = entry;
        if (typeof shortcut !== "string" || shortcut === "")
          throw new Error(`${at}'s shortcut must be a non-empty KeyboardEvent.key`);
        if (PAGE_KEYS.has(shortcut))
          throw new Error(`${at}'s shortcut ${JSON.stringify(shortcut)} is the page's own, ` +
            "as ?, Escape, Tab, Enter and space are");
        if (shortcuts.has(shortcut))
          throw new Error(`${at}'s shortcut ${JSON.stringify(shortcut)} is another entry's`);
        shortcuts.add(shortcut);
      }
      if ("icon" in entry) {
        if (typeof icon !== "string") throw new Error(`${at}'s icon must be a string`);
        if (icon.length === 0 || icon.length > MAX_ICON)
          throw new Error(`${at}'s icon of ${icon.length} bytes is not 1 to ${MAX_ICON}`);
        if (!ICON_DATA.test(icon))
          throw new Error(`${at}'s icon is not SVG path data: only ` +
            "MmLlHhVvCcSsQqTtAaZz, digits, . , - + e E and space");
      }
    }
    // A shortcut pressed on the canvas sends its own key, so it may be its
    // own entry's key but never another's.
    for (const { key, shortcut } of entries)
      if (shortcut !== undefined && shortcut !== key && keys.has(shortcut))
        throw new Error(`toolbar entry ${JSON.stringify(key)}'s shortcut ` +
          `${JSON.stringify(shortcut)} is entry ${JSON.stringify(shortcut)}'s key`);
    this.host.toolbar(entries);
  }

  // A highlight's b u32 words, copied; b covers the last draw's instances, and
  // later draws' instances must need at most b words.
  faces(a, b, c) {
    if (c !== 0n) throw new Error("highlight c must be zero");
    if (b < BigInt(this.need))
      throw new RangeError(`a highlight of ${b} words, fewer than the ` +
        `${this.need} the last draw's instances need`);
    const words = new Uint32Array(this.span(a, b * 4n).slice().buffer);
    this.host.highlight(words);
    this.words = words.length;
  }

  // A mesh, copied, that the host holds by handle c until an unmesh, with the
  // words its faces need. Typed arrays read the platform's byte order,
  // little-endian wherever this runs.
  mesh(a, b, c) {
    if (c <= 0n || c > MAX_HANDLE)
      throw new RangeError(`a mesh handle ${c} is not 1 to ${MAX_HANDLE}`);
    const handle = Number(c);
    if (this.meshes.has(handle))
      throw new Error(`a mesh of handle ${handle}, which is already held`);
    if (b < BigInt(MESH_HEAD))
      throw new RangeError(`a mesh's counts and origin need ${MESH_HEAD} ` +
        `bytes, got ${b}`);
    const span = this.span(a, b);
    const head = new DataView(span.buffer, span.byteOffset, MESH_HEAD);
    const vertexCount = head.getUint32(0, true);
    const triangleCount = head.getUint32(4, true);
    if (vertexCount === 0 || vertexCount > MAX_VERTICES)
      throw new RangeError(`a mesh of ${vertexCount} vertices, ` +
        `not 1 to ${MAX_VERTICES}`);
    const size = BigInt(MESH_HEAD) + 12n * BigInt(vertexCount) +
      6n * BigInt(triangleCount);
    if (b !== size)
      throw new RangeError(`a mesh of ${vertexCount} vertices and ` +
        `${triangleCount} triangles is ${size} bytes, not ${b}`);
    const origin = [8, 12, 16].map((k) => head.getUint32(k, true));
    for (const o of origin)
      if (o > MAX_ORIGIN)
        throw new RangeError(`a mesh origin ${o} is past ${MAX_ORIGIN}, ` +
          `so its grid positions would not all be exact in f32`);
    const bytes = span.slice();
    const vertices = new Uint16Array(bytes.buffer, MESH_HEAD, 6 * vertexCount);
    const triangles = new Uint16Array(bytes.buffer,
      MESH_HEAD + 12 * vertexCount, 3 * triangleCount);
    for (const index of triangles)
      if (index >= vertexCount)
        throw new RangeError(`a mesh index ${index} is not below its ` +
          `${vertexCount} vertices`);
    let face = 0;
    for (let k = 3; k < vertices.length; k += 6)
      face = Math.max(face, vertices[k]);
    this.host.mesh(handle, vertexCount, triangleCount, origin, vertices,
      triangles);

    this.meshes.set(handle, Math.floor(face / 32) + 1);
  }

  // A ground's numbers, copied, or none for b 0.
  ground(a, b, c) {
    if (c !== 0n) throw new Error("ground c must be zero");
    if (b === 0n) {
      this.host.ground(null);
      return;
    }
    if (b !== GROUND_BYTES && b !== FIT_BYTES)
      throw new RangeError(`a ground of ${b} bytes, not 0, ${GROUND_BYTES} or ${FIT_BYTES}`);
    const values = new Float32Array(this.span(a, b).slice().buffer);
    if (!values.every(Number.isFinite))
      throw new RangeError(`a ground of ${values.join(", ")}, not all finite`);
    this.host.ground(values);
  }

  // A labels record's entries, decoded, or none for b 0; every entry is read
  // before the host is called, so a malformed one reaches it with none.
  labels(a, b, c) {
    if (c !== 0n) throw new Error("labels c must be zero");
    const span = this.span(a, b);
    const v = new DataView(span.buffer, span.byteOffset, span.byteLength);
    const entries = [];
    for (let at = 0; at < span.length;) {
      const left = span.length - at;
      if (left < LABEL_HEAD || v.getUint32(at + 12, true) > left - LABEL_HEAD)
        throw new RangeError(`a labels span of ${b} bytes does not end on an ` +
          `entry: ${left} bytes are left at byte ${at}`);
      const [x, y, z] = [0, 4, 8].map((k) => v.getFloat32(at + k, true));
      if (![x, y, z].every(Number.isFinite))
        throw new RangeError(`label ${entries.length} at ${x}, ${y}, ${z}, ` +
          "not all finite");
      const end = at + LABEL_HEAD + v.getUint32(at + 12, true);
      let text;
      try {
        text = utf8.decode(span.subarray(at + LABEL_HEAD, end));
      } catch (e) {
        throw new Error(`label ${entries.length}'s UTF-8 is invalid`, { cause: e });
      }
      entries.push({ x, y, z, text });
      at = end;
    }
    this.host.labels(entries);
  }

  // A section's plane and colour, copied, or none for b 0.
  section(a, b, c) {
    if (c !== 0n) throw new Error("section c must be zero");
    if (b === 0n) {
      this.host.section(null);
      return;
    }
    if (b !== SECTION_BYTES)
      throw new RangeError(`a section of ${b} bytes, not 0 or ${SECTION_BYTES}`);
    const bytes = this.span(a, b).slice();
    const plane = new Float32Array(bytes.buffer, 0, 4);
    if (!plane.every(Number.isFinite))
      throw new RangeError(`a section of ${plane.join(", ")}, not all finite`);
    if (plane[0] === 0 && plane[1] === 0 && plane[2] === 0)
      throw new RangeError("a section's normal is zero");
    if (bytes[19] !== 0)
      throw new Error(`a section's colour byte 3 is ${bytes[19]}, not 0`);
    this.host.section(plane, bytes.subarray(16, 19));
  }

  unmesh(a, b, c) {
    if (b !== 0n || c !== 0n) throw new Error("unmesh b and c must be zero");
    if (a <= 0n || a > MAX_KEY || !this.meshes.has(Number(a)))
      throw new Error(`an unmesh of handle ${a}, which is not held`);
    if (this.drawn.has(Number(a)))
      throw new Error(`an unmesh of handle ${a}, which the last draw's ` +
        "instances name");
    this.host.unmesh(Number(a));
    this.meshes.delete(Number(a));
  }

  // b instances of held meshes, copied, drawn through matrix c; keeps
  // the handles the instances name and the most words an instance needs.
  draw(a, b, c) {
    const instances = this.span(a, b * BigInt(INSTANCE_BYTES)).slice();
    const matrix = this.span(c, MATRIX_BYTES);
    const v = new DataView(instances.buffer);
    const drawn = new Set();
    let need = 0;
    for (let at = 0; at < instances.length; at += INSTANCE_BYTES) {
      const handle = v.getUint32(at + 48, true);
      const flags = v.getUint32(at + 56, true);
      const offset = v.getUint32(at + 60, true);
      if (!this.meshes.has(handle))
        throw new Error(`a draw of handle ${handle}, which is not held`);
      if (flags > (1 | CAST_ONLY | MARKER))
        throw new Error(`a draw's flags ${flags} set a bit other than bits ` +
          "0, 1 and 2");
      if ((flags & (CAST_ONLY | MARKER)) === (CAST_ONLY | MARKER))
        throw new Error(`a draw's flags ${flags} set both bit 1, cast-only, ` +
          "and bit 2, marker: a marker instance is drawn and casts no shadow");
      if (instances[at + 67] !== 0)
        throw new Error(`a draw instance's colour byte 3 is ${instances[at + 67]}, ` +
          "not 0");
      if (offset !== NO_OFFSET) {
        const end = offset + this.meshes.get(handle);
        if (end > this.words)
          throw new RangeError(`a draw instance at offset ${offset} needs ${end} ` +
            `highlight words; the highlight has ${this.words}`);
        need = Math.max(need, end);
      }
      drawn.add(handle);
    }
    this.host.draw(instances, Number(b), matrix);
    this.drawn = drawn;
    this.need = need;
    this.drew = true;
    this.shown = true;
  }

  // Copies a delivery's pieces, each a Uint8Array or an ArrayBuffer, in order
  // into pages the module reserves, which it then owns, and answers their
  // address; rejects a delivery the module cannot reserve.
  place(...pieces) {
    this.live();
    const size = pieces.reduce((n, piece) => n + piece.byteLength, 0);
    if (size === 0) return 0n;
    const at = this.x.reserve(BigInt(size));
    if (at === 0n) throw new RangeError(`the module cannot reserve ${size} bytes`);
    let offset = Number(at);
    for (const piece of pieces) {
      const bytes = ArrayBuffer.isView(piece) ? piece : new Uint8Array(piece);
      new Uint8Array(this.x.memory.buffer, offset, bytes.length).set(bytes);
      offset += bytes.length;
    }
    return at;
  }
}
