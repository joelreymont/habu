// A foreign Wasm/browser peer, not a Habu build driver. The checked display.f
// fixture drives the production turn protocol, CLI and (with --chrome) DOM.
// With --chrome the page is served under an MCP Apps host's image policy,
// img-src 'self' data:, so its SVG renders only from a data: URL; that SVG
// must run no script, fetch no external reference and follow no link.
// A mounted viewport's resize turn carries the page's devicePixelRatio in
// thousandths as its a, Math.round(devicePixelRatio * 1000) in the page.
import assert from "node:assert/strict";
import { readFileSync, mkdirSync, writeFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { Module } from "../../src/lib/browser/turn.js";
import { LIGHT } from "../../src/lib/browser/viewport.js";
import { devtoolsPort, launch, stopGroup, until } from "../../src/lib/browser/chrome.mjs";

const [file, output, flag, chrome] = process.argv.slice(2);
if (!file || !output || (flag && (flag !== "--chrome" || !chrome)))
  throw new Error("usage: bun test/browser/display-peer.mjs MODULE OUTPUT [--chrome EXECUTABLE]");
const bytes = readFileSync(file);
mkdirSync(output, { recursive: true });
const records = [];
const host = {
  hello() {}, size: () => [640, 480], ratio: () => 1000,
  svg: (bytes) => records.push(["svg", bytes]),
  input: (enabled) => records.push(["input", enabled]),
  draw: () => records.push(["draw"]),
  ground: (plane) => records.push(["ground", plane]),
  tree() {}, text: (text) => records.push(["text", text]),
  settled: (rest, mark) => records.push(["settled", rest, mark]),
};
let module = await Module.load(bytes, host);
await module.start();
assert.deepEqual(records.map(([kind]) => kind), ["input", "svg"]);
assert.equal(records[0][1], false);
const copied = records[1][1];
const original = copied.slice();
// A later run can reuse its source buffer; growth also detaches memory views.
await module.typed("blue");
new Uint8Array(module.x.memory.buffer).fill(0);
module.x.memory.grow(1);
assert.deepEqual(copied, original, "SVG bytes must survive source mutation and memory growth");
module = await Module.load(bytes, host);
await module.start();
await module.light(LIGHT);
await module.typed("on");
assert.deepEqual(records.at(-1), ["input", true]);
await module.typed("off");
assert.deepEqual(records.at(-1), ["input", false]);
for (const [command, reason] of [
  ["empty", /positive/], ["negative", /positive/],
  ["outside", /outside the module/], ["past", /outside the module/],
  ["svg-reserved", /svg c must be zero/],
  ["flag", /input a must be 0 or 1/], ["negative-flag", /input a must be 0 or 1/],
  ["input-b", /input b and c must be zero/], ["input-c", /input b and c must be zero/],
  ["occlude", /occlude 7 before any draw/],
  ["settled-a", /settled a must be 0 or 1/],
  ["settled-b", /settled b must be zero when a is 0/],
  ["settled-negative", /a settled shown mark of -1, which must not be negative/],
  ["settled-c", /settled c must be 0 or 1/],
  ["settled-busy-c", /settled c must be zero when a is 0/],
  ["ground-c", /ground c must be zero/], ["ground-b", /a ground of 12 bytes, not 0, 40 or 84/],
  ["ground-outside", /outside the module/], ["ground-nan", /not all finite/],
]) {
  const count = records.length;
  await assert.rejects(module.typed(command), reason, command);
  assert.equal(records.length, count, `${command} must not reach the host`);
}
// display.f's start sends an svg and no draw: a settled of 1 may follow it.
// One before any draw or svg is checked on a module that has run no turn.
await module.typed("settled");
assert.deepEqual(records.at(-1), ["settled", true, 0n], "a settled of 1 after an svg alone");
const fresh = await Module.load(bytes, host);
assert.throws(() => fresh.settled(1n, 0n, 0n), /settled before any draw or svg/);
await assert.rejects(module.focus(new Uint8Array(17)), /whole 16-byte identities/, "a partial identity");
// A delivery the module cannot reserve, memory32's whole 4 GiB, is rejected by
// reserve before memory grows, and the instance keeps running.
const memory = () => module.x.memory.buffer.byteLength;
let before = memory();
await assert.rejects(module.load(new Uint8Array(2 ** 32)),
  (e) => e instanceof RangeError && /cannot reserve 4294967296 bytes/.test(e.message), "an unreservable delivery");
assert.equal(memory(), before, "a rejected delivery must not grow memory");
// reserve answers 0 for an empty, negative, past-memory32 or past-bound count
// and leaves memory as it was.
for (const n of [0n, -1n, 2n ** 32n, 2n ** 32n + 1n]) assert.equal(module.x.reserve(n), 0n, `reserve(${n})`);
assert.equal(memory(), before, "a rejected reserve must not grow memory");
await module.load(Uint8Array.of(0, 255, 16));
assert.deepEqual(records.at(-1), ["text", "load 00ff10"], "a later delivery after a rejected one");
// Echoing 32 identities passes ECHO's buffer, so each of these turns throws -1
// and rejects with that throw's record above throw 85, the module's code for
// an uncaught throw; the run still frees its delivery.
const thrown = "error[E-THROW]: nothing caught a throw of code -1\n  = code: -1\n" +
  "  = help: catch the code where the program can go on, or remove its cause\n\n";
await module.focus(new Uint8Array(16));
before = memory();
for (let i = 0; i < 5; i++)
  await assert.rejects(module.focus(new Uint8Array(512)),
    (e) => e.constructor === Error && e.message === `${thrown}throw 85`, "an echo past its buffer");
assert.equal(memory(), before, "turns that throw must free their deliveries");
const logged = [];
const consoleError = console.error;
console.error = (...args) => logged.push(args);
try {
  await module.typed("warn");
} finally {
  console.error = consoleError;
}
assert.deepEqual(logged, [["warned"]], "a run that returns sends its error text to console.error");
await assert.rejects(module.typed("warn-throw"),
  (e) => e.constructor === Error && e.message === "warned\nthrow 93", "error text above a throw's code");
for (const [command, text] of [["die", "warned"], ["die-255", "\uFFFDboom"]]) {
  module = await Module.load(bytes, host);
  await module.start();
  await assert.rejects(module.typed(command), (e) => e.cause instanceof WebAssembly.RuntimeError &&
    e.message === `${text}\n${e.cause.message}`, command);
  assert.match(module.ended, /^the module trapped and has ended: Error: /, command);
  assert.throws(() => module.run(), (e) => e.message === module.ended, `${command}: a run after the trap`);
}
// display.f's typed text that has it send the ground record STUDIO:KEY-FIT
// makes for a draw through matrix m over the casters' box and the plane.
const fitText = (m, box, plane = [0, 0, 1, 0]) => `fit ${Buffer.from(
  Float32Array.from([...m, ...plane, ...box]).buffer).toString("hex")}`;
// Clip x and y x / 2 - 1 and y / 2 - 1, depth 0.5 - z / 16: the plane z = 0
// seen from above, the studio's right +x and back -y. A box below the plane
// answers those alone, the 40-byte record.
const overhead = [0.5, 0, 0, 0, 0, 0.5, 0, 0, 0, 0, -0.0625, 0, -1, -1, 0.5, 1];
const scene = join(output, "scene.bin");
writeFileSync(scene, Uint8Array.of(0, 255, 16));
const cli = Bun.spawn([process.execPath, "src/lib/browser/host-cli.mjs", file, "--typed", "on", "--typed", "zero",
  "--typed", "settled", "--typed", "draw", "--typed", "unmesh", "--typed", "seam",
  "--typed", fitText(overhead, [-3, -2, -1, 4, 5, 0]), "--typed", "ground-none",
  "--load", scene,
  "--focus", "00".repeat(15) + "Ff",
  "--highlight", ""], { stdout: "pipe", stderr: "pipe" });
const [stdout, stderr, code] = await Promise.all([
  new Response(cli.stdout).text(), new Response(cli.stderr).text(), cli.exited,
]);
writeFileSync(join(output, "cli.txt"), stdout);
assert.equal(code, 0, stderr);
assert.equal(stdout, `hello\ninput 0\nsvg ${original.length} ${Buffer.from(original).toString("hex")}\ninput 1\ndraw 0\nsettled 1\n` +
  "mesh 1 6 2 0 0 0\nmesh 2 3 1 0 0 0\nmesh 3 3 1 0 0 0\nhighlight 2 0200000004000000\n" +
  "draw 5 1/1/0/0/ff7314/0/32768 2/2/0/0/30a040/65535/16384 " +
  "1/3/1/-/ffffff/0/0 1/4/0/-/2060c0/0/65535 3/5/0/-/30a040/0/0\n" +
  "draw 1 2/2/0/0/30a040/65535/16384\nunmesh 1\n" +
  "draw 1 2/2/0/0/30a040/65535/16384\n" +
  "mesh 4 4 2 100000 200000 300000\nmesh 5 4 2 139000 190000 299000\n" +
  "draw 2 4/8/0/-/ff7314/0/32768 5/9/0/-/ff7314/0/32768\n" +
  "ground 0 0 1 0 1 0 0 0 -1 0\nground none\n" +
  `text load 00ff10\ntext focus ${"00".repeat(15)}ff\ntext highlight \n`);
console.log("SVG/input protocol, independent copy, rejected records, identities, rejected delivery, " +
  "error text, mesh origins and CLI passed");

if (chrome) await browser();

async function browser() {
  const root = resolve("src/lib/browser");
  const requests = [];
  // /slow answers only once the test releases it.
  let releaseSlow;
  const slow = new Promise((resolve) => { releaseSlow = resolve; });
  // One shared server for every DOM case; fixture data changes through turns.
  const server = Bun.serve({ hostname: "127.0.0.1", port: 0, fetch(request) {
    const path = new URL(request.url).pathname;
    requests.push(path);
    if (path === "/slow") return slow.then(() => new Response("late"));
    if (path === "/module.wasm") return new Response(bytes, { headers: { "Content-Type": "application/wasm" } });
    if (path === "/") {
      const page = readFileSync(join(root, "index.html"), "utf8").replace('src="host.js"', 'src="peer-boot.js"');
      // An MCP Apps host's image policy: an SVG shown from any other source,
      // a blob: URL included, is blocked and fails the SVG cases.
      return new Response(page, { headers: { "Content-Type": "text/html",
        "Content-Security-Policy": "img-src 'self' data:" } });
    }
    if (path === "/peer-boot.js") return new Response(`
      import { Module } from '/turn.js';
      const load = Module.load;
      Module.load = async (...args) => window.subject = await load.call(Module, ...args);
      // Each key and set reaching the module, as [kind, key, mods or text].
      window.sent = [];
      const key = Module.prototype.key, set = Module.prototype.set;
      Module.prototype.key = function (k, mods) { sent.push(['key', k, mods]); return key.call(this, k, mods); };
      Module.prototype.set = function (k, text) { sent.push(['set', k, text]); return set.call(this, k, text); };
      await import('/host.js');
    `, { headers: { "Content-Type": "text/javascript" } });
    if (path === "/mount") return new Response(
      '<!doctype html><canvas tabindex="0" style="width:320px;height:240px"></canvas><script type="module" src="/mount-boot.js"></script>',
      { headers: { "Content-Type": "text/html" } });
    // Counts each instance's turns, keeps each resize turn's a in ratios, each
    // wheel turn's cells in wheels and each WebGPU device, so a disposed viewport's listeners and device can be
    // checked. Keeps each matchMedia list, since emulating another ratio fires
    // no change event. breakPipeline makes the next device's pipeline throw;
    // ignoreAbort fetches without the signal; deviceDelay holds each device
    // that many ms, then keeps in atDevice the modules loaded and the last
    // one's turns.
    if (path === "/mount-boot.js") return new Response(`
      import { Module } from '/turn.js';
      import { mount } from '/viewport.js';
      window.modules = []; window.devices = []; window.records = []; window.lists = [];
      const media = window.matchMedia;
      window.matchMedia = (query) => { const list = media.call(window, query); lists.push(list); return list; };
      const load = Module.load;
      Module.load = async (...args) => { const m = await load.call(Module, ...args); modules.push(m); m.turns = 0; m.ratios = []; m.wheels = [];
        return m; };
      const turn = Module.prototype.turn;
      Module.prototype.turn = function (event) { this.turns++;
        if (event && event[0] === 9n) this.ratios.push(Number(event[1]));
        if (event && event[0] === 7n) this.wheels.push(event.map(Number)); return turn.call(this, event); };
      const request = GPUAdapter.prototype.requestDevice;
      GPUAdapter.prototype.requestDevice = async function (...args) { const d = await request.apply(this, args);
        devices.push(d); d.lost.then((info) => { d.reason = info.reason; });
        if (window.deviceDelay) { await new Promise((r) => setTimeout(r, deviceDelay));
          window.atDevice = [modules.length, modules.at(-1)?.turns]; }
        if (window.breakPipeline) { breakPipeline = false; d.createRenderPipeline = () => { throw new Error('pipeline rejected'); }; }
        return d; };
      window.canvas = document.querySelector('canvas');
      window.mountOne = () => mountOn(canvas);
      window.mountOn = (target) => mount(target, { Module, module: window.moduleUrl ?? '/module.wasm',
        fetch: (url, init) => fetch(url, window.ignoreAbort ? { ...init, signal: undefined } : init),
        onTree: (tree, reveal) => records.push(['tree', tree, reveal]),
        onText: (text, error) => records.push(['text', text, error]),
        onSvg: (bytes) => records.push(['svg', bytes && bytes.length]),
        onInput: (enabled) => records.push(['input', enabled]), onLabels: () => {} });
      window.ready = true;
    `, { headers: { "Content-Type": "text/javascript" } });
    if (path === "/host.js" || path === "/viewport.js" || path === "/turn.js" || path === "/page.js" ||
        path === "/mcp.js")
      return new Response(Bun.file(join(root, path.slice(1))), { headers: { "Content-Type": "text/javascript" } });
    return new Response("not found", { status: 404 });
  } });
  const chromeLog = join(output, "chrome.log");
  const headless = launch(chrome, chromeLog);
  let socket, failure;
  try {
    const port = await devtoolsPort(headless.child, join(headless.dir, "DevToolsActivePort"), chromeLog);
    const target = await (await fetch(`http://127.0.0.1:${port}/json/new?about:blank`, { method: "PUT" })).json();
    socket = new WebSocket(target.webSocketDebuggerUrl);
    await new Promise((resolve, reject) => { socket.onopen = resolve; socket.onerror = reject; });
    let id = 0;
    const pending = new Map();
    socket.onmessage = ({ data }) => {
      const result = JSON.parse(data);
      if (result.id) { const { resolve, reject } = pending.get(result.id); pending.delete(result.id);
        result.error ? reject(new Error(JSON.stringify(result.error))) : resolve(result.result); }
    };
    const call = (method, params = {}) => new Promise((resolve, reject) => {
      pending.set(++id, { resolve, reject }); socket.send(JSON.stringify({ id, method, params }));
    });
    const evaluate = async (expression) => {
      const result = await call("Runtime.evaluate", { expression, awaitPromise: true, returnByValue: true });
      if (result.exceptionDetails) throw new Error(JSON.stringify(result.exceptionDetails));
      return result.result.value;
    };
    const command = (text) => evaluate(`subject.typed(${JSON.stringify(text)})`);
    const fit = (m, box, plane) => command(fitText(m, box, plane));
    await call("Page.enable");
    await call("Page.navigate", { url: `http://127.0.0.1:${server.port}/` });
    await until(() => evaluate("!!window.subject && !!document.querySelector('img')?.complete"))
      .catch(async (error) => { throw new Error(await evaluate("document.querySelector('#text')?.textContent"), { cause: error }); });
    const state = () => evaluate(`(() => {
      const canvas = document.querySelector('canvas'), image = document.querySelector('img');
      const r = canvas.getBoundingClientRect();
      return { disabled: document.querySelector('input').disabled, canvas: [r.width, r.height, canvas.width, canvas.height],
        visible: getComputedStyle(canvas).visibility, image: image?.src, natural: image && [image.naturalWidth, image.naturalHeight],
        fit: image && getComputedStyle(image).objectFit, text: document.querySelector('#text').textContent,
        error: document.querySelector('#text').className, script: window.svgScript ?? 0 };
    })()`);
    // Waits until the GPU has drawn the last draw, which the host may hold
    // back: an occlude first submits a held draw, then answers after it.
    const settle = () => evaluate(
      "(async () => { await subject.host.occlude(Float32Array.of(0, 0, 0, 1, 1, 1)); })()");
    // The screenshot's RGB at each clip-space [x, y] of the canvas, as the
    // page decodes it, once the last draw is drawn.
    const pixels = async (points) => {
      await settle();
      const { data } = await call("Page.captureScreenshot", { format: "png" });
      return evaluate(`(async () => {
        const image = new Image();
        image.src = "data:image/png;base64,${data}";
        await image.decode();
        const r = document.querySelector("canvas").getBoundingClientRect();
        const scale = image.naturalWidth / innerWidth;
        const c = document.createElement("canvas");
        [c.width, c.height] = [image.naturalWidth, image.naturalHeight];
        const context = c.getContext("2d");
        context.drawImage(image, 0, 0);
        return ${JSON.stringify(points)}.map(([x, y]) => [
          (r.left + (x + 1) * r.width / 2) * scale,
          (r.top + (1 - y) * r.height / 2) * scale,
        ]).map(([x, y]) => Array.from(context.getImageData(
          Math.floor(x), Math.floor(y), 1, 1).data.slice(0, 3)));
      })()`);
    };
    // display.f's draw: the left square's face 0 and face 1 centres, the
    // triangle's centre, the right square's centre, the background above
    // the squares, right of the triangle, the upper square's face 0 centre
    // and the flat triangle's centre.
    const points = [[-0.6333, -0.1333], [-0.3667, 0.1333], [-0.6333, 0.7667],
      [0.5, 0], [0, 0.7], [0.3667, 0.7667], [-0.6333, -0.9333]];
    const background = [255, 255, 255];
    const start = await state();
    assert.equal(start.disabled, true, "startup must preserve input(false)");
    assert.deepEqual(start.natural, [400, 100]);
    assert.equal(start.visible, "hidden");
    assert.equal(start.fit, "contain");
    assert.equal(start.script, 0);
    const pixel = await evaluate(`(() => { const c = document.createElement('canvas'); c.width=400; c.height=100;
      const ctx=c.getContext('2d'); ctx.drawImage(document.querySelector('img'),0,0);
      return Array.from(ctx.getImageData(200,50,1,1).data); })()`);
    assert.deepEqual(pixel, [214, 40, 40, 255], "the real browser must decode and render the SVG");
    await evaluate("window.oldImage=document.querySelector('img'); window.oldError=oldImage.onerror; window.oldLoad=oldImage.onload");
    await command("blue");
    await until(() => evaluate("document.querySelector('img')?.naturalHeight === 400"));
    const blue = await state();
    assert.deepEqual(blue.canvas, start.canvas, "SVG replacement must retain canvas layout and buffer size");
    const portrait = await call("Page.captureScreenshot", { format: "png" });
    writeFileSync(join(output, "portrait.png"), Buffer.from(portrait.data, "base64"));
    await evaluate("oldError?.call(oldImage, new Event('error')); oldLoad?.call(oldImage, new Event('load'))");
    assert.equal((await state()).error, "", "stale callbacks must not report an error");
    await command("text"); await command("tree");
    assert.equal((await state()).image, blue.image, "text and tree records must leave the viewport alone");
    // An entry stated closed opens from its toggle: the module sees b = 1 and
    // answers with the entry stated open over its child Bracket and Bracket's
    // dim child Bolt. The new tree's lines show each entry as stated, focus
    // stays on the toggle of the entry with the same key, and only Bolt's
    // line is dim; the toggle then closes it: b = 2, and focus stays.
    await command("shelf");
    const toggle = (label) =>
      `document.querySelector('#tree button[aria-label$=" ${label}"]')`;
    const shelf = toggle("Shelf");
    const expanded = (label) =>
      evaluate(`${toggle(label)}.getAttribute('aria-expanded')`);
    assert.equal(await expanded("Shelf"), "false", "an entry stated closed shows closed");
    await evaluate(`${shelf}.focus(); ${shelf}.click()`);
    await until(() => evaluate(
      "document.querySelector('#tree').textContent.includes('Bolt')"));
    assert.equal(
      await evaluate("document.querySelector('#text').textContent"), "opened",
      "the opening reaches the module with b = 1");
    assert.equal(await expanded("Shelf"), "true", "an entry stated open shows open");
    assert.equal(await evaluate(`document.activeElement === ${shelf}`), true,
      "the opened entry's toggle keeps focus across a changed tree");
    assert.equal(await expanded("Bracket"), "true", "a new entry stated open shows open");
    const dimmed = (label) => evaluate("[...document.querySelectorAll('#tree .tree-entry')]" +
      `.find((line) => line.lastChild.textContent === ${JSON.stringify(label)}).classList.contains('dim')`);
    assert.equal(await dimmed("Bolt"), true, "a dim entry's line has class dim");
    assert.equal(await dimmed("Bracket"), false, "an entry without dim has no class dim");
    await evaluate(`${shelf}.click()`);
    await until(() => evaluate(
      "!document.querySelector('#tree').textContent.includes('Bolt')"));
    assert.equal(
      await evaluate("document.querySelector('#text').textContent"), "closed",
      "the closing reaches the module with b = 2");
    assert.equal(await expanded("Shelf"), "false", "the closed entry shows closed");
    assert.equal(await evaluate(`document.activeElement === ${shelf}`), true,
      "the closed entry's toggle keeps focus across a changed tree");
    // The toolbar (page.js toolbar): each button's press, a menu item's press
    // and a shortcut pressed away from the canvas reach the module as the
    // entry's key, a range's input and a text's change as a set; a toolbar
    // stated again with only pressed and a value changed keeps each element
    // and the focus; ? opens the help screen of the entries with shortcuts, and
    // neither ? nor Escape reaches the module while it is open.
    await command("bar");
    const tool = (label) => `document.querySelector('#toolbar button[aria-label=${JSON.stringify(label)}]')`;
    const sent = () => evaluate("sent.slice(0)");
    const lastSent = async () => (await sent()).at(-1);
    await until(() => evaluate(`!!${tool("Fit")}`));
    const ICONS = { fit: "M4 9V4h5M20 9V4h-5M4 15v5h5M20 15v5h-5", grid: "M4 4h16v16H4zM4 12h16M12 4v16",
      shaded: "M12 3a9 9 0 1 0 0 18a9 9 0 1 0 0-18",
      wire: "M12 3l8 4.5v9L12 21l-8-4.5v-9zM12 12l8-4.5M12 12v9M12 12L4 7.5",
      find: "M11 4a7 7 0 1 0 0 14a7 7 0 1 0 0-14M20 20l-4-4" };
    const fitted = await evaluate(`(() => { const b = ${tool("Fit")}, p = b.querySelector('svg > path');
      const svg = p.parentNode;
      return { d: p.getAttribute('d'), title: b.title, keys: b.getAttribute('aria-keyshortcuts'),
        box: svg.getAttribute('viewBox'), size: svg.getBoundingClientRect().width, fill: svg.getAttribute('fill'),
        stroke: getComputedStyle(p).stroke, width: getComputedStyle(p).strokeWidth,
        caps: getComputedStyle(p).strokeLinecap + ' ' + getComputedStyle(p).strokeLinejoin,
        color: getComputedStyle(b).color, group: b.closest('[role=group]').getAttribute('aria-label') }; })()`);
    assert.deepEqual(fitted, { d: ICONS.fit, title: "Fit (Home)", keys: "Home", box: "0 0 24 24", size: 16, fill: "none",
      stroke: fitted.color, width: "2px", caps: "round round", color: fitted.color, group: "View" },
      "a button's icon is its entry's path, 16 px, stroked in currentColor, its tooltip label (shortcut)");
    assert.deepEqual(await evaluate(`[${tool("Note")}.textContent, ${tool("Note")}.title,
      !!${tool("Note")}.querySelector('svg'), ${tool("Note")}.hasAttribute('aria-keyshortcuts')]`),
      ["Note", "Note", false, false], "a button without an icon shows its label, its tooltip the label alone");
    assert.deepEqual(await evaluate(`[...document.querySelectorAll('#toolbar .cluster')]
      .map((c) => c.getAttribute('aria-label') ?? (c.querySelector('[aria-label]').getAttribute('aria-label')))`),
      ["View", "Style", "Cut", "Note", "Keyboard shortcuts"],
      "consecutive entries of one group are one cluster, the help button last");
    await evaluate(`${tool("Fit")}.click()`);
    await until(async () => (await lastSent())?.[1] === "bar-fit");
    assert.deepEqual(await lastSent(), ["key", "bar-fit", 0], "a button's press sends its entry's key");
    // Style's menu shows its pressed item's icon, Shaded's here.
    const style = tool("Style");
    assert.deepEqual(await evaluate(`[${style}.title, ${style}.querySelector('path').getAttribute('d')]`),
      ["Style", ICONS.shaded], "a menu button shows its pressed item's icon, its tooltip the group");
    // A range's input and a text's change send set; the page keeps neither.
    const range = "document.querySelector('#toolbar input[type=range]')";
    const find = "document.querySelector('#toolbar input[type=search]')";
    assert.deepEqual(await evaluate(`[${range}.min, ${range}.max, ${range}.value]`), ["0", "100", "50"]);
    await evaluate(`${range}.value = '30'; ${range}.dispatchEvent(new Event('input', { bubbles: true }))`);
    await until(async () => (await lastSent())?.[1] === "bar-cut");
    assert.deepEqual(await lastSent(), ["set", "bar-cut", "30"], "a range's input sends set with its value");
    await evaluate(`${find}.value = 'bolt'; ${find}.dispatchEvent(new Event('change', { bubbles: true }))`);
    await until(async () => (await lastSent())?.[1] === "bar-find");
    assert.deepEqual(await lastSent(), ["set", "bar-find", "bolt"], "a text's change sends set with its text");
    // The same entries with Grid and Wireframe pressed and the range at 70.
    await evaluate(`window.grid = ${tool("Grid")}; window.cut = ${range}; grid.focus()`);
    assert.equal(await evaluate("grid.getAttribute('aria-pressed')"), "false");
    await command("bar-on");
    assert.deepEqual(await evaluate(`[grid === ${tool("Grid")}, document.activeElement === grid,
      grid.getAttribute('aria-pressed'), cut === ${range}, cut.value, ${style}.querySelector('path').getAttribute('d')]`),
      [true, true, "true", true, "70", ICONS.wire],
      "a toolbar changed only in pressed and value keeps its elements and focus, updated in place");
    const tinted = await evaluate(`getComputedStyle(grid).backgroundColor !== getComputedStyle(${tool("Fit")}).backgroundColor`);
    assert.equal(tinted, true, "a pressed button is drawn tinted");
    // The menu opens below its button and its item's press sends the key.
    await evaluate(`${style}.click()`);
    const menu = "document.querySelector('#toolbar .menu')";
    await until(() => evaluate(`${menu}.matches(':popover-open')`));
    const items = await evaluate(`[...${menu}.querySelectorAll('button')].map((b) =>
      [b.querySelector('path').getAttribute('d'), b.querySelector('.menu-label').textContent,
       b.querySelector('kbd')?.textContent ?? null, b.getAttribute('aria-pressed')])`);
    assert.deepEqual(items, [[ICONS.shaded, "Shaded", null, "false"], [ICONS.wire, "Wireframe", "w", "true"]],
      "the menu lists each item's icon, label and shortcut");
    const placed = await evaluate(`(() => { const m = ${menu}.getBoundingClientRect(), b = ${style}.getBoundingClientRect();
      return [Math.round(m.right - b.right), m.top >= b.bottom]; })()`);
    assert.deepEqual(placed, [0, true], "the menu opens below its button's right edge");
    await evaluate(`${menu}.querySelector('button:last-child').click()`);
    await until(async () => (await lastSent())?.[1] === "bar-wire");
    assert.deepEqual(await lastSent(), ["key", "bar-wire", 0], "a menu item's press sends its key");
    assert.equal(await evaluate(`${menu}.matches(':popover-open')`), false, "a press closes the menu");
    // A range and a search field are as tall as a button, in its colour, with
    // no browser chrome; the range is 96 px wide, and the field leads with its
    // icon and shows its label only as placeholder and accessible name.
    const inputs = await evaluate(`(() => { const r = ${range}, f = ${find}, b = ${tool("Fit")};
      const tall = (el) => el.getBoundingClientRect().height, colour = (el) => getComputedStyle(el).color;
      return { range: [tall(r), r.getBoundingClientRect().width], field: tall(f.parentNode), button: tall(b),
        colour: [colour(r.parentNode) === colour(b), colour(f) === colour(b)],
        appearance: [getComputedStyle(r).appearance, getComputedStyle(f).appearance],
        find: [f.placeholder, f.getAttribute('aria-label'), f.parentNode.textContent,
          f.parentNode.firstChild.querySelector?.('path')?.getAttribute('d') ?? null] }; })()`);
    assert.deepEqual(inputs, { range: [28, 96], field: 28, button: 28, colour: [true, true],
      appearance: ["none", "none"], find: ["Find", "Find", "", ICONS.find] },
      "a range and a search field match the buttons, the field led by its icon with its label as placeholder");
    // The clusters' bounds, at twice their size, written to output as name.
    const shootBar = async (name) => {
      const clip = await evaluate(`(() => { const rs = [...document.querySelectorAll('#toolbar .cluster')]
        .map((c) => c.getBoundingClientRect());
        const x = Math.min(...rs.map((r) => r.left)) - 4, y = Math.min(...rs.map((r) => r.top)) - 4;
        return { x, y, width: Math.max(...rs.map((r) => r.right)) + 4 - x,
          height: Math.max(...rs.map((r) => r.bottom)) + 4 - y, scale: 2 }; })()`);
      const shot = await call("Page.captureScreenshot", { format: "png", clip });
      writeFileSync(join(output, name), Buffer.from(shot.data, "base64"));
    };
    // The toolbar shot in a frame wide enough for one line and in one narrow
    // enough to wrap, each two frames after the frame is width wide.
    const framed = async (width) => {
      await call("Emulation.setDeviceMetricsOverride", { width, height: 600, deviceScaleFactor: 1, mobile: false });
      await evaluate("new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r)))");
    };
    await framed(1280);
    await shootBar("toolbar.png");
    await framed(640);
    await shootBar("wrapped.png");
    await call("Emulation.clearDeviceMetricsOverride");
    await evaluate("new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r)))");
    // Keys: a shortcut away from the canvas presses its entry; ? opens the help
    // screen anywhere but in a text field; in a range, a moving key is the
    // range's even when it is a shortcut (Fit's Home), and other keys still
    // press their entries.
    const key = async (k, code, shift = false) => {
      for (const type of ["keyDown", "keyUp"])
        await call("Input.dispatchKeyEvent", { type, key: k, code, text: type === "keyDown" && k.length === 1 ? k : undefined,
          modifiers: shift ? 8 : 0 });
    };
    await evaluate(`${tool("Fit")}.focus()`);
    await key("g", "KeyG");
    await until(async () => (await lastSent())?.[1] === "bar-grid");
    assert.deepEqual(await lastSent(), ["key", "bar-grid", 0], "a shortcut away from the canvas sends its entry's press");
    await evaluate(`${find}.focus()`);
    const typedSince = (await sent()).length;
    await key("g", "KeyG");
    assert.equal(await evaluate(`${find}.value`), "boltg", "a shortcut in a text field is the field's text");
    await key("?", "Slash", true);
    assert.equal(await evaluate("!!document.querySelector('dialog.help')"), false, "? in a text field opens nothing");
    // A draw of 0 instances shows the canvas, which a hidden one cannot take focus.
    await command("zero");
    await evaluate(`${find}.value = 'bolt'`);
    assert.equal((await sent()).length, typedSince, "keys in a text field send nothing");
    await evaluate(`${range}.focus()`);
    const ranged = (await sent()).length;
    await key("Home", "Home");
    await until(() => evaluate(`${range}.value === '0'`));
    assert.equal(await evaluate(`${range}.value`), "0", "Home in a range moves it to its min");
    assert.deepEqual((await sent()).slice(ranged).filter(([kind, k]) => kind === "key" && k === "bar-fit"), [],
      "Home in a range is the range's, not Fit's shortcut");
    await key("g", "KeyG");
    await until(async () => (await lastSent())?.[1] === "bar-grid");
    assert.deepEqual(await lastSent(), ["key", "bar-grid", 0], "a shortcut that does not move a range presses its entry");
    await evaluate("document.querySelector('canvas').focus()");
    assert.equal(await evaluate("document.activeElement === document.querySelector('canvas')"), true);
    const heard = (await sent()).length;
    await key("?", "Slash", true);
    const help = "document.querySelector('dialog.help')";
    await until(() => evaluate(`!!${help}?.open`));
    const listed = await evaluate(`[...${help}.querySelectorAll('section')].map((s) => [s.querySelector('h3')?.textContent ?? '',
      [...s.querySelectorAll('dd')].map((dd, i) => [dd.querySelector('path')?.getAttribute('d') ?? null, dd.textContent,
        s.querySelectorAll('dt kbd')[i].textContent])])`);
    assert.deepEqual(listed, [["View", [[ICONS.fit, "Fit", "Home"], [ICONS.grid, "Grid", "g"]]],
      ["Style", [[ICONS.wire, "Wireframe", "w"]]]], "? on the canvas opens the help screen of the shortcut entries by group");
    await key("Escape", "Escape");
    await until(() => evaluate(`!${help}`));
    assert.equal(await evaluate("document.activeElement === document.querySelector('canvas')"), true,
      "closing the help screen returns focus where it was");
    await evaluate(`${tool("Keyboard shortcuts")}.click()`);
    await until(() => evaluate(`!!${help}?.open`));
    await key("?", "Slash", true);
    await until(() => evaluate(`!${help}`));
    assert.equal((await sent()).length, heard, "neither ? nor Escape reaches the module around the help screen");
    await command("bar-none");
    assert.equal(await evaluate("document.querySelector('#toolbar').childElementCount"), 0, "[] removes the toolbar");
    // The blue image the cases below expect, shown again.
    await command("blue");
    await until(() => evaluate("document.querySelector('img')?.naturalHeight === 400"));
    console.log(`Headless Chrome toolbar: presses, menu and shortcut sent ${JSON.stringify((await sent())
      .filter(([kind]) => kind === "key").map(([, k]) => k))}; sets ${JSON.stringify((await sent())
      .filter(([kind]) => kind === "set").map(([, k, t]) => `${k}=${t}`))}; help listed ${listed.map(([g, entries]) =>
      `${g}: ${entries.map(([, l, k]) => `${l} ${k}`).join(", ")}`).join("; ")}; screenshots ${join(output,
      "toolbar.png")} and ${join(output, "wrapped.png")}`);
    await command("off");
    await evaluate("document.querySelector('input').value='red'; document.querySelector('form').dispatchEvent(new Event('submit',{cancelable:true}))");
    assert.equal((await state()).image, blue.image, "disabled form must not dispatch a typed turn");
    await command("on");
    assert.equal((await state()).disabled, false);
    await evaluate("document.querySelector('input').value='red'; document.querySelector('form').requestSubmit()");
    await until(() => evaluate("document.querySelector('img')?.naturalWidth === 400"));
    assert.equal(await evaluate("document.querySelector('input').value"), "");
    await command("draw");
    const drawn = await state();
    assert.equal(drawn.image, undefined, "nonempty draws also clear SVG");
    assert.equal(drawn.visible, "visible");
    assert.deepEqual(drawn.canvas, start.canvas);
    const [face0, face1, triangle, right, above, upper, flat] =
      await pixels(points);
    const apart = (a, b, by) => a.some((v, k) => Math.abs(v - b[k]) > by);
    assert.ok(face0[0] > face0[1] && face0[1] > face0[2] &&
      Math.max(...face0) > 60 && Math.min(...face0) < 200,
      `the orange square's face 0 keeps its hue, neither black nor washed ` +
      `out, got ${face0}`);
    assert.ok(flat[1] > flat[0] && flat[1] > flat[2],
      `the green flat triangle stays green, got ${flat}`);
    assert.ok(apart(face1, face0, 40),
      `the marked face 1 ${face1} reads apart from the unmarked face 0 ${face0}`);
    assert.ok(right[2] > right[1] && right[1] > right[0],
      `the selected white square takes the mark's blue, got ${right}`);
    assert.ok(triangle[2] > triangle[1] && triangle[1] > triangle[0],
      `the triangle's face 34, highlighted in word 1, takes the mark's blue, got ${triangle}`);
    assert.deepEqual(above, background,
      `the background is white, got ${above}`);
    // A row at y -0.8 across the flat triangle's slanted edge x + y = -1.3,
    // one point per canvas pixel: 4x multisampling blends an edge pixel.
    const step = 2 / drawn.canvas[2];
    const row = Array.from({ length: Math.ceil(0.2 / step) + 1 },
      (_, k) => [-0.6 + k * step, -0.8]);
    const edge = (await pixels(row)).find((c) => c.every((v, k) =>
      Math.min(flat[k], 255) + 10 <= v && v <= Math.max(flat[k], 255) - 10));
    assert.ok(edge, `a pixel on the flat triangle's edge lies between ` +
      `${flat} and the background`);
    // display.f's metal: the same draw with the orange square metallic.
    await command("metal");
    const [metal] = await pixels(points);
    assert.ok(apart(metal, face0, 30) && metal[0] > metal[1] &&
      metal[1] > metal[2],
      `the metal orange face 0 ${metal} reads apart from the dielectric ` +
      `${face0} and keeps its hue`);
    console.log(`Headless Chrome pixels: orange face 0 ${face0}, blue ` +
      `${upper}, marked orange face 1 ${face1}, marked metal triangle ` +
      `${triangle}, marked white ${right}, background ${above}, flat ` +
      `triangle ${flat}, its edge ${edge}, metal orange face 0 ${metal}`);
    // display.f's labels under that draw's identity matrix: Centre's bottom
    // centre at the canvas's centre and Hole A's at its upper left quarter
    // point; Out, past x = 1, and Behind, before the near plane, are not
    // placed. labels-none removes them.
    const labelled = () => evaluate(`(() => {
      const c = document.querySelector('canvas').getBoundingClientRect();
      return Array.from(document.querySelectorAll('div.label'), (el) => {
        const r = el.getBoundingClientRect();
        return [el.textContent, (r.left + r.right) / 2 - c.left, r.bottom - c.top];
      });
    })()`);
    await command("labels");
    const marks = await labelled();
    const [cssWidth, cssHeight] = drawn.canvas;
    assert.deepEqual(marks.map(([text]) => text), ["Centre", "Hole A"],
      `only the labels inside the clip volume are placed, got ${JSON.stringify(marks)}`);
    for (const [[text, x, y], [wantX, wantY]] of marks.map((mark, k) =>
      [mark, [[cssWidth / 2, cssHeight / 2], [cssWidth / 4, cssHeight / 4]][k]]))
      assert.ok(Math.abs(x - wantX) <= 0.5 && Math.abs(y - wantY) <= 0.5,
        `${text}'s bottom centre at ${x}, ${y}, not ${wantX}, ${wantY}`);
    await settle();
    const labelShot = await call("Page.captureScreenshot", { format: "png" });
    writeFileSync(join(output, "labels.png"), Buffer.from(labelShot.data, "base64"));
    // Resized after still, the module draws nothing, yet the labels follow
    // the new size through the last draw's matrix. Back at its size, metal
    // draws that draw again.
    const resized = async (width, height) => {
      const before = await evaluate(`document.querySelector("canvas").width`);
      await evaluate(`(() => { const { style } = document.querySelector("canvas");
        style.width = ${JSON.stringify(width)}; style.height = ${JSON.stringify(height)}; })()`);
      await until(() => evaluate(`document.querySelector("canvas").width !== ${before}`));
      return evaluate(`(() => { const r = document.querySelector("canvas").getBoundingClientRect();
        return [r.width, r.height]; })()`);
    };
    await command("still");
    const [smallWidth, smallHeight] = await resized("200px", "150px");
    const moved = await labelled();
    assert.deepEqual(moved.map(([text]) => text), ["Centre", "Hole A"],
      `a resize keeps the placed labels, got ${JSON.stringify(moved)}`);
    for (const [[text, x, y], [wantX, wantY]] of moved.map((mark, k) =>
      [mark, [[smallWidth / 2, smallHeight / 2], [smallWidth / 4, smallHeight / 4]][k]]))
      assert.ok(Math.abs(x - wantX) <= 0.5 && Math.abs(y - wantY) <= 0.5,
        `after a resize with no draw ${text}'s bottom centre at ${x}, ${y}, not ${wantX}, ${wantY}`);
    await resized("", "");
    await command("metal");
    await command("labels-none");
    assert.deepEqual(await labelled(), [], "labels of none remove every label");
    console.log(`Headless Chrome labels under the identity in a ${cssWidth} by ` +
      `${cssHeight} canvas: ${JSON.stringify(marks)}, resized to ${smallWidth} by ` +
      `${smallHeight} with no draw: ${JSON.stringify(moved)}`);
    // display.f's occlude against that draw: the box behind the left square
    // answers 0, the box below every instance 1.
    await command("occlude");
    const occluded = (await state()).text;
    assert.equal(occluded, "occluded 0001 7",
      `the hidden box fails and the open one passes, got ${occluded}`);
    // A box from past the near plane to behind the left square passes, and
    // so does one whose front face lies on the square's depth.
    await command("edges");
    const edges = (await state()).text;
    assert.equal(edges, "occluded 0101 8",
      `the box across the near plane and the flush box pass, got ${edges}`);
    // 4097 boxes, all below every instance but the last, behind the left
    // square.
    await command("many");
    const many = (await state()).text;
    assert.equal(many, "occluded 0100 4096 9",
      `4096 open boxes pass and the hidden last one fails, got ${many}`);
    // display.f's flush: 64 small boxes from the left square's own z, seen
    // face on through the identity, then tilted against the view; however a
    // box's depth and the square's round, each box passes. metal draws the
    // metal draw again for the cases after.
    const flushed = `occluded ${"01".repeat(64)} 11`;
    await command("flush");
    const facing = (await state()).text;
    assert.equal(facing, flushed, `every box flush with the square passes, got ${facing}`);
    await command("tilt");
    await command("flush");
    const tilted = (await state()).text;
    assert.equal(tilted, flushed,
      `every box flush with the tilted square passes, got ${tilted}`);
    await command("metal");
    console.log(`Headless Chrome occlude: ${occluded}, ${edges}, ${many}, flush ` +
      `face on and tilted ${[facing, tilted].map((t) => t.split(" ")[1].match(/../g).filter((b) => b === "01").length)} of 64`);
    await evaluate(`(() => { window.texts = []; window.text = subject.host.text;
      subject.host.text = (s) => { texts.push(s); text(s); }; })()`);
    await command("pick");
    const picks = await evaluate("subject.host.text = text, texts");
    const [half, one] = [0x3F000000, 0x3F800000];
    assert.deepEqual(picks.toSorted(), [`picked 1 1 ${half} 1`,
      `picked 3 0 ${half} 2`, `picked -1 0 ${one} 3`,
      `picked -1 0 ${one} 4`].toSorted(),
      "each pick answers its pixel's instance, face and depth, or none; " +
      `the page's text, where a failed pick goes: ${(await state()).text}`);
    // display.f's section keeps x >= -0.5 of the metal draw. The left
    // square's half past it is cut away to the background. The squares'
    // normals, +z, face away from the eye at -z, so the square's kept half is
    // a back face, painted the cap's c03060 exactly; the green triangle above
    // it faces the eye and stays lit as it was. A pick on the cut half
    // answers none, and one on the cap the square's face 1. Of two boxes, the
    // one behind the left square, which failed the view test, passes through
    // the cut half, and one wholly on the cut side, behind only cut surfaces,
    // fails. section-none draws the metal draw whole again.
    const cutPoints = [[-0.7, 0], [-0.3, 0], [-0.35, 0.6]];
    const whole = await pixels(cutPoints);
    await command("section");
    const [gone, cap, kept] = await pixels(cutPoints);
    assert.deepEqual(gone, background, `the cut half reads the background, got ${gone}`);
    assert.deepEqual(cap, [0xc0, 0x30, 0x60], `the kept back face reads the cap's bytes, got ${cap}`);
    assert.deepEqual(kept, whole[2], `the front triangle stays lit as ${whole[2]}, got ${kept}`);
    const cutPicks = await evaluate(`Promise.all(${JSON.stringify(cutPoints.slice(0, 2))}.map(([x, y]) => {
      const c = document.querySelector("canvas");
      return subject.host.pick(BigInt(Math.floor((x + 1) * c.width / 2)),
        BigInt(Math.floor((1 - y) * c.height / 2))); }))`);
    assert.deepEqual(cutPicks, [[-1, 0, one], [1, 1, half]],
      `a pick on the cut half answers none and one on the cap face 1, got ${JSON.stringify(cutPicks)}`);
    const cutBoxes = await evaluate(`(async () => Array.from(await subject.host.occlude(Float32Array.of(
      -0.7, -0.2, 0.6, -0.3, 0.2, 0.8, -0.9, -0.9, 0.6, -0.6, -0.6, 0.8))))()`);
    assert.deepEqual(cutBoxes, [1, 0],
      `the box behind the cut half passes and the box wholly cut fails, got ${cutBoxes}`);
    await command("section-none");
    const restored = await pixels(cutPoints);
    assert.deepEqual(restored, whole, `section none draws the whole, got ${JSON.stringify(restored)}`);
    console.log(`Headless Chrome section: cut ${gone}, cap ${cap}, front ${kept}, picks ` +
      `${JSON.stringify(cutPicks)}, boxes ${cutBoxes}, none ${JSON.stringify(restored)}`);
    // z 0.5 through the matrix's 2z + 0.5 over w 2 is depth 0.75.
    await command("nearer");
    const nearer = (await state()).text;
    assert.equal(nearer, `picked 6 1 ${0x3F400000} 5`,
      `a pick through a moved matrix with w 2 answers the nearer instance, ` +
      `its face and its depth, got ${nearer}`);
    console.log(`Headless Chrome picks: ${picks.join("; ")}; ${nearer}`);
    // Mesh 1 drawn by no instance, then unmeshed: only the triangle stays.
    await command("unmesh");
    const [left0, left1, alone, right1, over, top] = await pixels(points);
    const unmeshed = [left0, left1, right1, over, top];
    assert.deepEqual(unmeshed, unmeshed.map(() => background),
      `mesh 1's pixels are background, got ${JSON.stringify(unmeshed)}`);
    assert.deepEqual(alone, triangle,
      `the triangle is still drawn, got ${alone}`);
    console.log(`Headless Chrome pixels after unmesh: triangle ${alone}, ` +
      `mesh 1's and background ${JSON.stringify(unmeshed)}`);
    // A draw of 0 instances after a shown SVG shows the canvas, cleared.
    await command("red"); await command("zero");
    const zero = await state();
    assert.equal(zero.image, undefined); assert.equal(zero.visible, "visible");
    assert.deepEqual(zero.canvas, start.canvas);
    const cleared = await pixels(points);
    assert.deepEqual(cleared, points.map(() => background),
      `a draw of 0 instances clears to white, got ${JSON.stringify(cleared)}`);
    console.log(`Headless Chrome pixels after 0 instances: ` +
      JSON.stringify(cleared));
    // Nothing drawn hides nothing.
    await command("occlude");
    const open = (await state()).text;
    assert.equal(open, "occluded 0101 7",
      `after a draw of 0 instances both boxes pass, got ${open}`);
    console.log(`Headless Chrome occlude after 0 instances: ${open}`);
    await shadowed();
    await traced();
    await seamed();
    await evaluate("oldError?.call(oldImage,new Event('error'))");
    assert.equal((await state()).error, "");
    await command("broken");
    await until(() => evaluate("document.querySelector('#text').className === 'error'"));
    assert.match((await state()).text, /SVG image/);
    await command("red");
    await until(() => evaluate("document.querySelector('img')?.naturalWidth === 400"));
    await evaluate("document.querySelector('img').click()");
    assert.equal((await state()).script, 0);
    assert.equal(requests.includes("/svg-external"), false, "SVG image must not fetch external references");
    assert.equal(requests.includes("/svg-link"), false, "SVG image must not navigate links");
    await command("text");
    const shot = await call("Page.captureScreenshot", { format: "png" });
    writeFileSync(join(output, "display.png"), Buffer.from(shot.data, "base64"));
    writeFileSync(join(output, "dom.json"), JSON.stringify(await state(), null, 2));
    console.log("Headless Chrome: inert SVG rendering, replacement, " +
      "draw clearing, stale callbacks, errors, input control and tree " +
      "opening passed");
    await rested();
    await mounted();

    // display.f's ground z = 0, +z up, under an orange unit box on it at x
    // and y -0.5 to 0.5, mesh 100 drawn by the host straight from the page,
    // seen straight down through x / 2, y / 2. The key, from the view's upper
    // left, casts the box's shadow down and right on screen. A draw
    // through another matrix first has display.f fit the ground to it.
    // marked(m, list) draws mesh 100's box as each [box, flags, id, colour]
    // of list, in its order, a box being its [lowest x, y, z, highest x, y,
    // z]; boxes(m, list, flags) draws each box of list, orange, with id 0 and
    // the instances' flags; box(m, k, flags) draws the unit box scaled by k about
    // the world's origin.
    async function shadowed() {
      const unitBox = [-0.5, -0.5, 0, 0.5, 0.5, 1];
      await evaluate(`(() => {
        // +-x, +-y and +-z as octahedral i16s.
        const octahedral = [[[-32767, 0], [32767, 0]], [[0, -32767], [0, 32767]],
          [[32767, 32767], [0, 0]]];
        const vertices = new Int16Array(24 * 6), triangles = new Uint16Array(36);
        for (let f = 0; f < 6; f++) {
          const [j, s] = [f >> 1, f & 1];
          [[0, 0], [1, 0], [1, 1], [0, 1]].forEach(([p, q], k) => {
            const g = [0, 0, 0];
            [g[j], g[(j + 1) % 3], g[(j + 2) % 3]] = [s, p, q];
            vertices.set([...g, 0, ...octahedral[j][s]], 6 * (4 * f + k));
          });
          triangles.set([0, 1, 2, 0, 2, 3].map((k) => 4 * f + k), 6 * f);
        }
        subject.host.mesh(100, 24, 12, [0, 0, 0], new Uint16Array(vertices.buffer), triangles);
        window.marked = (m, list) => {
          const instances = list.map(([b, flags, id, colour]) => {
            const inst = new DataView(new ArrayBuffer(72));
            [b[3] - b[0], 0, 0, 0, b[4] - b[1], 0, 0, 0, b[5] - b[2], b[0], b[1], b[2]]
              .forEach((v, j) => inst.setFloat32(4 * j, v, true));
            inst.setUint32(48, 100, true); inst.setUint32(52, id, true);
            inst.setUint32(56, flags, true); inst.setUint32(60, 0xFFFFFFFF, true);
            colour.forEach((v, j) => inst.setUint8(64 + j, v));
            inst.setUint16(70, 32768, true);
            return Array.from(new Uint8Array(inst.buffer));
          });
          subject.host.draw(Uint8Array.from(instances.flat()), instances.length, Float32Array.from(m));
        };
        window.boxes = (m, list, flags = 0) =>
          marked(m, list.map((b) => [b, flags, 0, [0xff, 0x73, 0x14]]));
        window.box = (m, k = 1, flags = 0) =>
          boxes(m, [${JSON.stringify(unitBox)}.map((v) => k * v)], flags);
      })()`);
      const down = [0.5, 0, 0, 0, 0, 0.5, 0, 0, 0, 0, -0.25, 0, 0, 0, 0.5, 1];
      // down orbited 180° about +z, and turned 180° about x to look up.
      const orbited = [-0.5, 0, 0, 0, 0, -0.5, 0, 0, 0, 0, -0.25, 0, 0, 0, 0.5, 1];
      const below = [0.5, 0, 0, 0, 0, -0.5, 0, 0, 0, 0, 0.25, 0, 0, 0, 0.5, 1];
      // In clip space: the floor in the box's shadow, its mirror through the
      // box's centre, a floor point far from both and the box's top.
      const points = [[0.2, -0.4], [-0.2, 0.4], [-0.5, -0.5], [0, 0]];
      // The shade is 183 by the studio's terms (greyed).
      const grey = (c) => c.every((v) => v >= 175 && v <= 205) &&
        Math.max(...c) - Math.min(...c) <= 20;
      await command("ground");
      await evaluate(`box(${JSON.stringify(down)})`);
      await settle();
      const shot = await call("Page.captureScreenshot", { format: "png" });
      writeFileSync(join(output, "shadow.png"), Buffer.from(shot.data, "base64"));
      const [shade, mirror, far, top] = await pixels(points);
      assert.ok(grey(shade), `the floor away from the key is in neutral grey shadow, got ${shade}`);
      assert.deepEqual(mirror, background, `its mirror on the key's side is white, got ${mirror}`);
      assert.deepEqual(far, background, `the floor far from the box is white, got ${far}`);
      assert.ok(top[0] > top[1] && top[1] > top[2], `the box keeps its orange, got ${top}`);
      const picked = await evaluate(`(() => {
        const [x, y] = ${JSON.stringify(points[0])}, c = document.querySelector("canvas");
        return subject.host.pick(BigInt(Math.floor((x + 1) * c.width / 2)),
          BigInt(Math.floor((1 - y) * c.height / 2))); })()`);
      assert.deepEqual(picked, [-1, 0, 0x3F800000], `a pick on the shadow answers none, got ${picked}`);
      // A section keeping x >= 0.6 cuts the whole box away: it casts no
      // shadow, and a box wholly on the cut side fails the key test too.
      await evaluate(`subject.host.section([1, 0, 0, -0.6], Uint8Array.of(0xc0, 0x30, 0x60));
        box(${JSON.stringify(down)})`);
      await settle();
      const [cutFloor] = await pixels(points);
      assert.deepEqual(cutFloor, background,
        `the floor behind a box the section cuts away is white, got ${cutFloor}`);
      const cutKey = await evaluate(`(async () => Array.from(await subject.host.occlude(
        Float32Array.of(-5, -5, -5, 0.55, 5, 5))))()`);
      assert.deepEqual(cutKey, [0],
        `a box wholly on the cut side fails both tests, got ${cutKey}`);
      // section(null) holds from the next draw: the box drawn whole again.
      await evaluate(`subject.host.section(null, null); box(${JSON.stringify(down)})`);
      await settle();
      // The canvas's pixel row through the shadow's floor point: its greys are
      // the traced rays', and from its darkest pixel out to each end the
      // penumbra brightens without a band or a step.
      const width = await evaluate(`document.querySelector("canvas").width`);
      const places = Array.from({ length: width }, (_, k) =>
        [(2 * k + 1) / width - 1, points[0][1]]);
      const row = await pixels(places);
      const rowRays = shares(places.map(([x, y]) => [2 * x, 2 * y]), [unitBox], [1, 0, 0],
        [0, 1, 0]);
      const wrong = off(row, rowRays);
      assert.equal(wrong.length, 0, `the row's greys are the rays' ${wrong.map((k) =>
        greyed(rowRays[k]))}, got ${wrong.map((k) => row[k])} at pixels ${wrong}`);
      const darkest = row.reduce((d, c, k) => (c[0] < row[d][0] ? k : d), 0);
      let rise = 0;
      for (const step of [-1, 1]) {
        const end = step < 0 ? 0 : width - 1;
        for (let k = darkest; k !== end; k += step) {
          const [c, next] = [row[k], row[k + step]];
          rise = Math.max(rise, next[0] - c[0]);
          assert.ok(next.every((v, j) => v >= c[j] && v - c[j] <= 6),
            `along the row out from pixel ${darkest}, pixel ${k} ${c} then ${next}`);
        }
      }
      // The key, the view's, keeps its place on screen as the camera orbits.
      await fit(orbited, unitBox);
      await evaluate(`box(${JSON.stringify(orbited)})`);
      const [turned, turnedMirror] = await pixels(points);
      assert.ok(grey(turned) && Math.abs(turned[0] - shade[0]) <= 20,
        `orbited 180°, the shadow stays on the same screen side, got ${turned}`);
      assert.deepEqual(turnedMirror, background, `orbited, the mirror stays white, got ${turnedMirror}`);
      // The box, the casters' box and the camera scaled by 1e-12 draw the same
      // picture.
      const small = down.map((v, k) => (k < 12 ? v * 1e12 : v));
      await fit(small, unitBox.map((v) => v * 1e-12));
      await evaluate(`box(${JSON.stringify(small)}, 1e-12)`);
      const [tiny] = await pixels(points);
      assert.ok(grey(tiny), `the box at 1e-12 scale casts the shadow, got ${tiny}`);
      await command("ground");
      // display.f's key against the box at half scale inside the casters'
      // box, the key's rays rising toward -x and +y: the camera sees all four
      // boxes. The key test fails for the box behind the caster, whose every
      // ray to the softbox meets it, and passes for the box beside it, the box
      // around the scene, which clear rays cross, and the box at y 0.5..0.6,
      // hidden from the key's centre but crossed by rays from the softbox's
      // edge that pass the caster: boxes at y -0.35..-0.3, -0.4..-0.3 in x,
      // -5..5 and y -0.55..-0.45.
      await evaluate(`box(${JSON.stringify(down)}, 0.5)`);
      await command("key");
      const sights = (await state()).text;
      assert.equal(sights, "occluded 01030303 10",
        `the key test fails behind the caster and passes beside it, around it and ` +
        `past it from the softbox's edge, got ${sights}`);
      // A resize after the last draw is drawn leaves both tests that draw's.
      // After an SVG display.f's resize turn draws nothing, so occlude runs
      // between them. At 2 by 2 pixels shade would be one pixel, whose centre
      // lies under the caster, and depth would have samples no small box covers.
      const sized = async (side) => {
        const before = await evaluate(`document.querySelector("canvas").width`);
        await evaluate(`(() => { const { style } = document.querySelector("canvas");
          style.width = style.height = ${JSON.stringify(side)}; })()`);
        await until(() => evaluate(`document.querySelector("canvas").width !== ${before}`));
      };
      await command("red");
      await evaluate(`box(${JSON.stringify(down)}, 0.5)`);
      await settle();
      await sized("2px");
      await command("key");
      const shrunk = (await state()).text;
      assert.equal(shrunk, sights, `occlude after a resize answers the last draw's, got ${shrunk}`);
      // Each draw after a resize shades at the buffer's size, and a marker
      // draw after one drawn at the old size draws its markers at the new.
      const pin = JSON.stringify([[unitBox, 4, 1, [0x14, 0xff, 0x73]]]);
      await evaluate(`box(${JSON.stringify(down)})`);
      await settle();
      await evaluate(`marked(${JSON.stringify(down)}, ${pin})`);
      await settle();
      await sized("");
      await evaluate(`marked(${JSON.stringify(down)}, ${pin})`);
      const [resizedMarker] = await pixels([[0, 0]]);
      assert.ok(resizedMarker[1] > resizedMarker[0] && resizedMarker[1] > resizedMarker[2],
        `a marker drawn after a resize shows at the centre, got ${resizedMarker}`);
      await evaluate(`box(${JSON.stringify(down)})`);
      const [regrown, regrownMirror] = await pixels(points);
      assert.ok(grey(regrown), `after resizes and a draw the floor is in shadow, got ${regrown}`);
      assert.deepEqual(regrownMirror, background, `and its mirror is white, got ${regrownMirror}`);
      // Tilted 45° about x, the key turns with the view and stands nearly
      // overhead: the floor just past the box's +x side, x 0.55 and y 0, is
      // in shadow, rays seeing 0.063 of the softbox, and the floor a key
      // that kept its place would shade, x 0.6 and y 1, is white.
      const h = Math.SQRT1_2;
      const tilted = [0.5, 0, 0, 0, 0, 0.5 * h, 0.2 * h, 0, 0, 0.5 * h, -0.2 * h, 0, 0, 0, 0.5, 1];
      await fit(tilted, unitBox);
      await evaluate(`box(${JSON.stringify(tilted)})`);
      const [leaning, kept] = await pixels([[0.275, 0], [0.3, 0.5 * h]]);
      assert.ok(leaning.every((v) => v < 200) && Math.max(...leaning) - Math.min(...leaning) <= 20,
        `tilted 45°, the floor beside the box is in shadow, got ${leaning}`);
      assert.deepEqual(kept, background, `tilted 45°, the floor behind the box is white, got ${kept}`);
      // From below, the floor point shadowed from above is at y 0.4.
      await fit(below, unitBox);
      await evaluate(`box(${JSON.stringify(below)})`);
      const [under] = await pixels([[0.2, 0.4]]);
      assert.deepEqual(under, background, `a camera below the ground shows no shadow, got ${under}`);
      await command("key");
      const beneath = (await state()).text;
      assert.equal(beneath, "occluded 01010101 10", `a draw of no shadow passes no key test, got ${beneath}`);
      // zoomed looks down at world x 0.15..0.65 and y -1.05..-0.55, past the
      // box's y -0.5: its centre is the floor point shade read, which the box
      // outside the view shades as a cast-only instance and which is white with
      // no instance.
      const zoomed = [4, 0, 0, 0, 0, 4, 0, 0, 0, 0, -0.25, 0, -1.6, 3.2, 0.5, 1];
      await fit(zoomed, unitBox);
      await evaluate(`subject.host.draw(new Uint8Array(0), 0, Float32Array.from(${JSON.stringify(zoomed)}))`);
      const [bare] = await pixels([[0, 0]]);
      assert.deepEqual(bare, background, `the floor in view with no instance is white, got ${bare}`);
      await evaluate(`box(${JSON.stringify(zoomed)}, 1, 2)`);
      const [outside] = await pixels([[0, 0]]);
      assert.ok(grey(outside), `a cast-only box outside the view shades the floor in view, got ${outside}`);
      // The cast-only box in view casts the shadow the drawn box casts and
      // leaves its own pixels as the ground's, a neutral grey or white, which
      // a pick passes through.
      await command("ground");
      await evaluate(`box(${JSON.stringify(down)}, 1, 2)`);
      const [castShade, , , castTop] = await pixels(points);
      assert.deepEqual(castShade, shade, `a cast-only box casts the drawn box's shadow, got ${castShade}`);
      assert.ok(castTop.every((v) => v === castTop[0]),
        `a cast-only box leaves the ground's neutral pixels, got ${castTop}`);
      const castPick = await evaluate(`(() => { const c = document.querySelector("canvas");
        return subject.host.pick(BigInt(Math.floor(c.width / 2)), BigInt(Math.floor(c.height / 2))); })()`);
      assert.deepEqual(castPick, [-1, 0, 0x3F800000], `a pick on a cast-only box answers none, got ${castPick}`);
      await command("ground-none");
      await command("ground");
      await command("key");
      const remade = (await state()).text;
      // clears made since the draw hold every ray clear, so the key test hides no box.
      assert.equal(remade, "occluded 03030303 10", `marks made since the draw hide no box, got ${remade}`);
      await command("ground-none");
      await evaluate(`box(${JSON.stringify(down)})`);
      const [none] = await pixels(points);
      assert.deepEqual(none, background, `with no ground the floor is white, got ${none}`);
      // Three draws in one task while the GPU may be busy: at most one frame
      // is drawn at once, and the GPU's finish draws the last with no pick or
      // occlude to submit it.
      await evaluate(`(() => {
        const get = GPUCanvasContext.prototype.getCurrentTexture;
        window.painted = 0;
        window.unwrap = () => { GPUCanvasContext.prototype.getCurrentTexture = get; };
        GPUCanvasContext.prototype.getCurrentTexture = function () { painted++; return get.call(this); };
        for (const k of [0.5, 0.75, 1]) box(${JSON.stringify(down)}, k);
        window.atOnce = painted; })()`);
      const atOnce = await evaluate("atOnce");
      assert.ok(atOnce <= 1, `three draws in one task drew ${atOnce} frames at once, not at most 1`);
      await until(() => evaluate("painted > atOnce"));
      await evaluate("unwrap()");
      // A pick after two draws in one task reads the second, held back while
      // the first is on the GPU: the corner box's instance misses the centre.
      const corner = [0.6, 0.6, 0, 0.9, 0.9, 0.3];
      await evaluate(`boxes(${JSON.stringify(down)}, [${JSON.stringify(corner)}])`);
      await settle();
      const heldPick = await evaluate(`(() => { const c = document.querySelector("canvas");
        boxes(${JSON.stringify(down)}, [${JSON.stringify(corner)}]); box(${JSON.stringify(down)});
        return subject.host.pick(BigInt(Math.floor(c.width / 2)), BigInt(Math.floor(c.height / 2))); })()`);
      assert.deepEqual(heldPick, [0, 0, 0x3E800000], `a pick after two draws reads the second, got ${heldPick}`);
      // Marker instances (flags bit 2) are drawn over the model. Inside the orange
      // unit box, a green marker at z 0.5..0.6 and after it in the instances a blue
      // one at z 0.2..0.4: the centre shows the green one, nearer of the two
      // though drawn first, and a pick there answers it. The section keeping
      // x >= 0.5 cuts the orange box and neither marker. A marker casts no
      // shadow and hides no box from occlude's view test.
      const [orange, blue, green] = [[0xff, 0x73, 0x14], [0x14, 0x73, 0xff], [0x14, 0xff, 0x73]];
      const markers = [[unitBox, 0, 1, orange], [[-0.1, -0.1, 0.5, 0.1, 0.1, 0.6], 4, 3, green],
        [[-0.2, -0.2, 0.2, 0.2, 0.2, 0.4], 4, 2, blue]];
      const centrePick = () => evaluate(`(() => { const c = document.querySelector("canvas");
        return subject.host.pick(BigInt(Math.floor(c.width / 2)), BigInt(Math.floor(c.height / 2))); })()`);
      const greenest = (c) => c[1] > c[0] && c[1] > c[2];
      const bluest = (c) => c[2] > c[0] && c[2] > c[1];
      await evaluate(`marked(${JSON.stringify(down)}, ${JSON.stringify(markers)})`);
      const [overCentre, overBlue] = await pixels([[0, 0], [0.075, 0.075]]);
      assert.ok(greenest(overCentre), `the nearer marker shows over the box at the centre, got ${overCentre}`);
      assert.ok(bluest(overBlue), `the farther marker shows over the box beside it, got ${overBlue}`);
      const markPick = await centrePick();
      assert.equal(markPick[0], 3, `a pick at the centre answers the nearer marker, got ${markPick}`);
      await evaluate(`subject.host.section([1, 0, 0, -0.5], Uint8Array.of(0xc0, 0x30, 0x60))`);
      await evaluate(`marked(${JSON.stringify(down)}, ${JSON.stringify(markers)})`);
      const [cutCentre, cutBox] = await pixels([[0, 0], [-0.15, 0.15]]);
      assert.ok(greenest(cutCentre), `the section leaves the marker whole, got ${cutCentre}`);
      assert.deepEqual(cutBox, background, `and cuts the box beside it away, got ${cutBox}`);
      const cutPick = await centrePick();
      assert.equal(cutPick[0], 3, `a pick on the section's cut side answers the marker, got ${cutPick}`);
      await evaluate(`subject.host.section(null, null)`);
      await command("ground");
      await evaluate(`marked(${JSON.stringify(down)}, [[${JSON.stringify(unitBox)}, 4, 1, ${JSON.stringify(orange)}]])`);
      const [unshaded] = await pixels(points);
      assert.deepEqual(unshaded, background, `a marker casts no shadow, got ${unshaded}`);
      await command("ground-none");
      await evaluate(`marked(${JSON.stringify(down)}, [[${JSON.stringify(unitBox)}, 4, 1, ${JSON.stringify(orange)}]])`);
      const underMarker = await evaluate(`(async () => Array.from(await subject.host.occlude(
        Float32Array.of(-0.2, -0.2, 0.1, 0.2, 0.2, 0.2))))()`);
      assert.deepEqual(underMarker, [1], `a box under a marker passes the view test, got ${underMarker}`);
      console.log(`Headless Chrome ground: shadow ${shade}, mirror ${mirror}, far ${far}, ` +
        `box ${top}, row darkest ${row[darkest]} rising at most ${rise}, orbited ${turned}, ` +
        `1e-12 scale ${tiny}, key ${sights}, after a resize ${shrunk} and ${regrown}, ` +
        `marker ${resizedMarker}, tilted ${leaning}, ` +
        `from below ${under}, outside the view bare ${bare} and cast-only ${outside}, ` +
        `cast-only in view shade ${castShade} top ${castTop} pick ${castPick}, no ground ${none}, ` +
        `markers ${overCentre} over ${overBlue} pick ${markPick}, cut ${cutCentre} beside ${cutBox} ` +
        `pick ${cutPick}, shadow ${unshaded}, box under ${underMarker}`);
    }

    // The share V of the key's softbox the ground z = 0 sees at each [x, y]
    // past boxes, in a view whose right and up are right and up: 60 x 36 rays
    // over the softbox's half extents 0.45 and 0.27 about the key's
    // direction, the view's. A point on a box's edge counts as under it;
    // traced() judges no point whose filter reads one, where the map keeps
    // its error (viewport.js's SHADOW_SIDE).
    function shares(points, boxes, right, up) {
      const dot = (a, b) => a[0] * b[0] + a[1] * b[1] + a[2] * b[2];
      const cross = (a, b) => [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2],
        a[0] * b[1] - a[1] * b[0]];
      const unit = (a) => a.map((v) => v / Math.hypot(...a));
      const key = unit([-0.4, 0.6, 0.7]), across = unit(cross([0, 1, 0], key));
      const above = cross(key, across), back = cross(right, up);
      const rays = [];
      for (let i = 0; i < 60; i++) for (let j = 0; j < 36; j++) {
        const [u, v] = [0.45 * ((2 * i + 1) / 60 - 1), 0.27 * ((2 * j + 1) / 36 - 1)];
        const d = key.map((k, n) => k + u * across[n] + v * above[n]);
        rays.push([0, 1, 2].map((n) => dot(d, [right[n], up[n], back[n]])));
      }
      const hits = (p, d, b) => {
        let [near, far] = [0, Infinity];
        for (let k = 0; k < 3; k++) {
          const [s, t] = [(b[k] - p[k]) / d[k], (b[3 + k] - p[k]) / d[k]];
          [near, far] = [Math.max(near, Math.min(s, t)), Math.min(far, Math.max(s, t))];
        }
        return near <= far;
      };
      return points.map(([x, y]) =>
        1 - rays.filter((d) => boxes.some((b) => hits([x, y, 0], d, b))).length / rays.length);
    }

    // The grey, 0 to 255 unrounded, of ground that sees v of the softbox, as
    // viewport.js's shadow shades it in a view straight down, the key 0.7 /
    // sqrt(1.01) along the ground's up: the sky straight up is 0.6, outside
    // the rim, and the key's irradiance there 3 times its direction's up.
    function greyed(v) {
      const key = 3 * 0.7 / Math.sqrt(1.01) / Math.PI;
      const c = (0.6 + key * v) / (0.6 + key);
      return 255 * (1.055 * c ** (1 / 2.4) - 0.055);
    }

    // The colours that are not the grey of their share v, 0.1 either way and
    // then one grey: each one's index.
    function off(colours, vs) {
      return vs.flatMap((v, k) => (colours[k].every((c) =>
        c >= greyed(Math.max(v - 0.1, 0)) - 1 && c <= greyed(Math.min(v + 0.1, 1)) + 1) ? [] : [k]));
    }

    // Four scenes on the ground z = 0, drawn from the page and seen straight
    // down, the screen's right along -x and 270 world units to clip's 1 up
    // the screen, so the key's rays rise toward 0.5547 x - 0.8321 y: box A
    // 40 mm a side at the origin with box B 80 x 80 x 200 at x 38, y -232;
    // A alone; a wall 300 x 4 x 200 beside a box 60 x 60 x 40; and a plate
    // 120 x 120 x 10 floating at z 150 over a base 50 x 50 x 30. Over a grid
    // of ground pixels more than a pixel from every box seen from above (a
    // box's own top, which hides the ground under the plate, and the edge
    // pixels multisampling blends with it) and whose filter reads no texel
    // centred exactly on the edge of a box's footprint on the ground, inside
    // the closed footprint and outside the open one (there the shadow map's
    // edge lies, which keeps its error of up to a map texel, viewport.js's
    // SHADOW_SIDE, so the rays cannot say its V), the grey is that of the V
    // viewport.js's shadow reads, which this case models: its box over
    // shade's texels about the fragment, weighed as shadow weighs them, of
    // the traced rays' V at each texel's centre (shade is half the canvas,
    // its texel two pixels square from the top left), the ground hidden
    // under a box included, so a point near a box or a sharp shadow edge
    // carries them as the renderer does. At -22, 44, where rays see 0.432 of
    // the softbox past A and B, 0.501 past A and 0.854 past B, the grey is
    // 210..226, about the rays' 218.
    async function traced() {
      const A = [0, 0, 0, 40, 40, 40], B = [38, -232, 0, 118, -152, 200];
      const wall = [-150, 0, 0, 150, 4, 200], low = [-30, 25, 0, 30, 85, 40];
      const base = [-25, -25, 0, 25, 25, 30], plate = [-60, -60, 150, 60, 60, 160];
      const point = [-22, 44];
      const [, , width, height] = (await state()).canvas;
      const [sx, sy] = [height / width / 270, 1 / 270];
      const view = [-sx, 0, 0, 0, 0, -sy, 0, 0, 0, 0, -1 / 400, 0, 0, 0, 0.75, 1];
      const world = ([x, y]) => [-x / sx, -y / sy];
      const clip = ([x, y]) => [(2 * x + 1) / width - 1, 1 - (2 * y + 1) / height];
      const cells = [];
      for (let y = 2; y < height; y += 5) for (let x = 2; x < width; x += 5) cells.push([x, y]);
      // World units per canvas pixel, along x and y.
      const pixel = Math.max(2 / width / sx, 2 / height / sy);
      // Shade's size, and the texels and weights the box over shade reads
      // along one axis for the fragment at canvas pixel c, as shadow's a, n
      // and e place them.
      const size = [Math.ceil(width / 2), Math.ceil(height / 2)];
      const taps = (c, s) => {
        const a = Math.max(Math.min(0.5 * (c + 0.5) - 2, s - 4), 0), n = Math.floor(a), e = a - n;
        return [[n, 1 - e], [n + 1, 1], [n + 2, 1], [n + 3, 1], [n + 4, e]]
          .filter(([, w]) => w > 0).map(([k, w]) => [k, w / 4]);
      };
      // The world point at the centre of shade's texel t, numbered by rows.
      const centre = (t) => world(clip([2 * (t % size[0]) + 0.5, 2 * Math.floor(t / size[0]) + 0.5]));
      const seen = [];
      for (const [scene, boxes] of [["A and B", [A, B]], ["A", [A]],
        ["a wall and a low box", [wall, low]], ["a plate over a base", [base, plate]]]) {
        const all = [0, 1, 2].map((k) => Math.min(...boxes.map((b) => b[k])))
          .concat([3, 4, 5].map((k) => Math.max(...boxes.map((b) => b[k]))));
        await fit(view, all);
        await evaluate(`boxes(${JSON.stringify(view)}, ${JSON.stringify(boxes)})`);
        const edge = ([x, y]) => boxes.some((b) => b[2] <= 0 && b[5] >= 0 &&
          x >= b[0] && x <= b[3] && y >= b[1] && y <= b[4] &&
          !(x > b[0] && x < b[3] && y > b[1] && y < b[4]));
        const judged = cells.map((c) => [c, taps(c[0], size[0]).flatMap(([i, wi]) =>
          taps(c[1], size[1]).map(([j, wj]) => [j * size[0] + i, wi * wj]))])
          .filter(([c, box]) => { const [x, y] = world(clip(c)); return boxes.every((b) =>
            Math.hypot(Math.max(b[0] - x, x - b[3], 0), Math.max(b[1] - y, y - b[4], 0)) > pixel) &&
            box.every(([t]) => !edge(centre(t))); });
        const here = judged.map(([c]) => clip(c)), boxed = judged.map(([, box]) => box);
        const texels = [...new Set(boxed.flat().map(([t]) => t))];
        const share = new Map(shares(texels.map(centre), boxes, [-1, 0, 0], [0, -1, 0])
          .map((v, k) => [texels[k], v]));
        const means = boxed.map((box) => box.reduce((v, [t, w]) => v + w * share.get(t), 0));
        const colours = await pixels(here);
        const wrong = off(colours, means);
        const shaded = means.filter((v) => v < 1).length;
        assert.ok(shaded > 100 && wrong.length === 0, `under ${scene} the ` +
          `ground's greys are the filtered rays' at ${shaded} shaded points, got ${wrong.length} wrong, first ${wrong.slice(0, 8).map((k) =>
          `${colours[k]} at ${world(here[k])} for ${means[k]}`).join("; ")}`);
        if (scene !== "A and B") { seen.push(`${scene} ${here.length} points, ${shaded} shaded`); continue; }
        const [grey] = await pixels([[-sx * point[0], -sy * point[1]]]);
        assert.ok(grey.every((v) => v >= 210 && v <= 226), `under A and B the grey at ` +
          `-22, 44 is the rays' ${greyed(shares([point], boxes, [-1, 0, 0], [0, -1, 0])[0])}, got ${grey}`);
        seen.push(`${scene} ${here.length} points, ${shaded} shaded, ${grey} at -22, 44`);
      }
      const shot = await call("Page.captureScreenshot", { format: "png" });
      writeFileSync(join(output, "traced.png"), Buffer.from(shot.data, "base64"));
      await command("ground-none");
      await evaluate(`subject.host.draw(new Uint8Array(0), 0, Float32Array.from(${JSON.stringify(view)}));
        subject.host.unmesh(100)`);
      console.log(`Headless Chrome traced rays: the ground's greys are the filtered rays', ${seen.join("; ")}`);
    }

    // display.f's seam: meshes 4 and 5, one orange plane split along a shared
    // edge, reach its grid positions by different origins. Under the rotated
    // transform the plane's colour is uniform (one normal, an orthographic
    // matrix), so every canvas pixel along the edge, from 10% to 90% of it,
    // has that colour: a gap would blend in the white background. The edge's
    // grid y is +-20000 about the transform's centre, so its ends are
    // +-20000 2^-15 times R's y column (0.48, 0.6, 0.64), x and y by the
    // matrix's 0.6. The plane's colour is read 6 pixels to each side. Those
    // samples all lie within the box top shadowed draws, a uniform orange
    // square of NDC half side 0.25, so the plane is also read at grid x
    // 110000 and 170000 on the centre's y, 10000 inside each mesh's far side:
    // -+30000 2^-15 times R's x column (0.8, 0, -0.6), x by the matrix's 0.6,
    // NDC x -+0.44, y 0, outside that square.
    async function seamed() {
      await command("seam");
      const [, , width, height] = (await state()).canvas;
      const half = 0.6 * 20000 / 32768, end = [0.48 * half, 0.6 * half];
      const along = [end[0] * width / 2, -end[1] * height / 2];
      const length = Math.hypot(...along);
      const off = [-along[1] / length * 12 / width, -along[0] / length * 12 / height];
      const n = Math.ceil(0.8 * length);
      const edge = Array.from({ length: n + 1 }, (_, k) => -0.8 + 1.6 * k / n)
        .map((t) => [t * end[0], t * end[1]]);
      const sides = edge.flatMap(([x, y]) => [[x + off[0], y + off[1]], [x - off[0], y - off[1]]]);
      const inside = [-1, 1].map((s) => [s * 0.6 * 0.8 * 30000 / 32768, 0]);
      const seen = await pixels([...edge, ...sides, ...inside]);
      const [line, beside, within] = [seen.slice(0, edge.length),
        seen.slice(edge.length, edge.length + sides.length), seen.slice(edge.length + sides.length)];
      const plane = beside[0];
      const near = (a, b) => a.every((v, k) => Math.abs(v - b[k]) <= 2);
      assert.ok(plane[0] > plane[1] && plane[1] > plane[2],
        `the plane beside the edge is orange, got ${plane}`);
      within.forEach((c, k) => assert.ok(near(c, plane),
        `mesh ${4 + k} at NDC ${inside[k]} is the plane's ${plane}, got ${c}`));
      beside.forEach((c, k) => assert.ok(near(c, plane),
        `the plane ${k & 1 ? "after" : "before"} the edge at sample ${k >> 1} is ${plane}, got ${c}`));
      line.forEach((c, k) => assert.ok(near(c, plane),
        `the shared edge's pixel ${k} of ${n + 1} is the plane's ${plane}, got ${c}`));
      console.log(`Headless Chrome seam: ${n + 1} pixels along the edge of meshes with ` +
        `different origins, each the plane's ${plane}`);
    }

    // #viewport's aria-busy (page.js busy): absent after every draw so far,
    // which no settled record followed; from "rest", a draw and its settled
    // in one run, "true" at once and "false" only after that draw's GPU work
    // is done; "true" again from a later draw, kept once that draw is on
    // screen, until a settled names it. data-shown, the shown mark of the
    // settled record that a "false" is for, is kept while busy and follows a
    // later settled's mark in rest. data-fault is "true" while a settled
    // states a fault in its mark's place, of the same mark included, and
    // absent at a rest that states none. An svg and its settled in one run are
    // "true" until the image's decode() settles, held here until released.
    // The log keeps each aria-busy the page sets and each
    // onSubmittedWorkDone and decode() as it settles, before viewport.js's
    // reaction to it.
    async function rested() {
      const aria = "document.querySelector('#viewport').getAttribute('aria-busy')";
      const shown = "document.querySelector('#viewport').getAttribute('data-shown')";
      const fault = "document.querySelector('#viewport').getAttribute('data-fault')";
      // A draw, as an SVG shows now and "rest" draws again what a resize would.
      await command("zero");
      assert.equal(await evaluate(aria), null,
        "a module that sends no settled record leaves #viewport without aria-busy");
      await settle();
      await evaluate(`(() => {
        window.busyLog = [];
        const viewport = document.querySelector('#viewport');
        viewport.setAttribute = function (name, value) {
          if (name === 'aria-busy') busyLog.push(value);
          return Element.prototype.setAttribute.call(this, name, value);
        };
        const done = GPUQueue.prototype.onSubmittedWorkDone;
        GPUQueue.prototype.onSubmittedWorkDone = function () {
          return done.call(this).then((v) => { busyLog.push('done'); return v; });
        };
      })()`);
      await command("rest");
      await until(() => evaluate(`${aria} === 'false'`));
      assert.deepEqual(await evaluate("busyLog"), ["true", "done", "false"],
        "aria-busy goes false only once the settled draw's GPU work is done");
      await command("busy");
      assert.equal(await evaluate(aria), "true", "a settled of 0 is busy with no draw");
      await command("zero");
      assert.equal(await evaluate(aria), "true", "a draw after the settled one is busy");
      await settle();
      assert.equal(await evaluate(aria), "true",
        "a draw on screen that no settled record names stays busy");
      await command("settled");
      await until(() => evaluate(`${aria} === 'false'`));
      assert.equal(await evaluate(shown), "0", "a settled of b 0 shows the mark 0");
      await command("busy");
      assert.equal(await evaluate(aria), "true", "a settled of 0 is busy again");
      assert.equal(await evaluate(shown), "0", "busy keeps the last mark");
      await command("shown");
      assert.equal(await evaluate(aria), "false", "a settled of 1 naming a draw on screen rests");
      assert.equal(await evaluate(shown), "7", "a settled of 1 with b 7 sets data-shown 7");
      assert.equal(await evaluate(fault), null, "a settled of c 0 sets no data-fault");
      await command("fault");
      assert.equal(await evaluate(shown), "7", "a fault keeps its mark");
      assert.equal(await evaluate(fault), "true", "a settled of c 1 of the same mark sets data-fault");
      await command("settled");
      assert.equal(await evaluate(shown), "0", "a settled of another mark in rest sets it");
      assert.equal(await evaluate(fault), null, "a settled of c 0 removes data-fault");
      await evaluate(`(() => {
        const decode = HTMLImageElement.prototype.decode;
        HTMLImageElement.prototype.decode = function () {
          const decoding = decode.call(this);
          return new Promise((resolve, reject) => {
            window.releaseDecode = () => {
              HTMLImageElement.prototype.decode = decode;
              decoding.finally(() => busyLog.push('decoded')).then(resolve, reject);
            };
          });
        };
      })()`);
      await command("blue-rest");
      assert.equal(await evaluate(aria), "true", "an svg is busy until its image is decoded");
      assert.equal(await evaluate(shown), "0", "an svg's settled waits to set its mark");
      await evaluate("releaseDecode()");
      await until(() => evaluate(`${aria} === 'false'`));
      assert.equal(await evaluate(shown), "3", "an svg's settled sets its mark once decoded");
      assert.deepEqual((await evaluate("busyLog")).slice(-3), ["true", "decoded", "false"],
        "an svg's settled goes false only once its image's decode() settles");
      // An svg whose image fails to decode rests once decode() rejects.
      await command("broken");
      await command("shown");
      await until(() => evaluate(`${aria} === 'false' && ${shown} === '7'`))
        .catch(() => assert.fail("an svg whose image fails to decode rests once decode() rejects"));
      // "window" sends, in one run, a tree whose slice leaves lines #side
      // shows unfilled and a settled naming the draw on screen, which "busy"
      // made busy; the page asks for those lines once the run ends. That
      // settled, stated before the module saw the ask, never rests the view,
      // nor does the ask's answer, which states nothing settled; a later
      // settled does. The empty tree after it leaves later cases no lines to
      // ask for.
      await command("zero");
      await command("settled");
      await until(() => evaluate(`${aria} === 'false'`));
      await command("busy");
      await evaluate("busyLog.length = 0");
      await command("window");
      await until(() => evaluate("document.querySelector('#text').textContent.startsWith('scrolled 0 ')"))
        .catch(() => assert.fail("a tree's unfilled lines are asked for"));
      assert.equal(await evaluate(aria), "true", "a scrolled ask holds the view busy past a settled before it");
      assert.ok(!(await evaluate("busyLog")).includes("false"),
        `aria-busy stays "true" from the tree to the ask's answer: ${JSON.stringify(await evaluate("busyLog"))}`);
      await command("settled");
      await until(() => evaluate(`${aria} === 'false'`))
        .catch(() => assert.fail("a settled after the scrolled ask rests the view"));
      await command("tree");
      console.log(`Headless Chrome rest: aria-busy ${JSON.stringify(await evaluate("busyLog"))}`);
    }

    // viewport.js alone on a page that owns only a canvas: mount, turns,

    // dispose, and a second mount of the same canvas.
    async function mounted() {
      await call("Page.navigate", { url: `http://127.0.0.1:${server.port}/mount` });
      await until(() => evaluate("window.ready === true"));
      const svgLength = original.length;
      // Under a ratio other than headless Chrome's 1, so a host answering a
      // constant 1000 fails. The ratio is cleared only once the viewport is
      // disposed: a viewport still mounted would resize at its next frame.
      const scale = (ratio) => call("Emulation.setDeviceMetricsOverride",
        { width: 0, height: 0, deviceScaleFactor: ratio, mobile: false });
      await scale(2);
      await evaluate("(async () => { window.first = await mountOne(); })()");
      assert.deepEqual(await evaluate("records"), [["input", true], ["input", false], ["svg", svgLength]],
        "mount enables input, then the start turn's records arrive");
      await until(() => evaluate("modules[0].ratios.length > 0"));
      assert.deepEqual(await evaluate("modules[0].ratios"), [2000],
        "the mount's resize carries devicePixelRatio 2 in thousandths");
      assert.equal(await evaluate("canvas.style.visibility"), "hidden");
      await evaluate("first.post({ kind: 'typed', text: 'draw' })");
      await evaluate("first.post({ kind: 'typed', text: 'text' })");
      assert.deepEqual((await evaluate("records")).slice(3), [["svg", null], ["text", "still here", false]],
        "a draw removes the shown SVG");
      assert.equal(await evaluate("canvas.style.visibility"), "visible");
      // Scenes and identities reach the module as load, focus and highlight
      // events; display.f echoes each one's bytes in a text record.
      const ids = ["0123456789abcdefFEDCBA9876543210", "00".repeat(15) + "ff"];
      await evaluate("first.load(new TextEncoder().encode('scene'))");
      await evaluate("first.load(Uint8Array.of(0, 255).buffer)");
      await evaluate(`first.focus(${JSON.stringify(ids)})`);
      await evaluate("first.highlight([])");
      assert.deepEqual((await evaluate("records")).slice(5), [
        ["text", "load 7363656e65", false], ["text", "load 00ff", false],
        ["text", `focus ${ids.join("").toLowerCase()}`, false], ["text", "highlight ", false],
      ], "load, focus and highlight carry their bytes to the module");
      const turns = await evaluate("modules[0].turns");
      for (const bad of ["['0123']", `['${"g".repeat(32)}']`, `['${ids[1]}', 7]`, `[, '${ids[1]}']`, "'" + ids[1] + "'"])
        assert.match(await evaluate(`(() => { try { first.highlight(${bad}); } catch (e) { return String(e); } })()`),
          /TypeError: identit/, bad);
      assert.equal(await evaluate("modules[0].turns"), turns, "a malformed identity list runs no turn");
      // A wheel 100, 60 CSS pixels into the 320x240 canvas, its 640x480
      // buffer under ratio 2, turns with the pointer at buffer pixel 200, 120.
      await evaluate(`(() => { const r = canvas.getBoundingClientRect();
        canvas.dispatchEvent(new WheelEvent('wheel', { clientX: r.left + 100, clientY: r.top + 60,
          deltaY: 3, cancelable: true })); })()`);
      await until(() => evaluate("modules[0].wheels.length > 0"));
      assert.deepEqual(await evaluate("modules[0].wheels"), [[7, 0, 6, 640, 480, 0, 0, 200, 120]],
        "a wheel on the mounted canvas carries the pointer in buffer pixels");
      const key = "(canvas.dispatchEvent(new KeyboardEvent('keydown', { key: 'a' })), modules[0].turns)";
      const before = await evaluate("modules[0].turns");
      assert.equal(await evaluate(key), before + 1, "a key on the mounted canvas runs a turn");
      const listeners = async (expression) => {
        const { result } = await call("Runtime.evaluate", { expression });
        return (await call("DOMDebugger.getEventListeners", { objectId: result.objectId })).listeners.length;
      };
      assert.ok(await listeners("canvas") > 0 && await listeners("window") > 0, "a mounted viewport listens");
      await evaluate("first.dispose()");
      await until(() => evaluate("devices[0].reason !== undefined"));
      assert.equal(await evaluate("devices[0].reason"), "destroyed", "dispose releases the GPU device");
      await call("Emulation.clearDeviceMetricsOverride");
      assert.deepEqual([await listeners("canvas"), await listeners("window"), await listeners("lists.at(-1)")], [0, 0, 0],
        "dispose removes every listener");
      assert.equal(await evaluate(key), before + 1, "a key on a disposed canvas runs no turn");
      assert.equal(await evaluate("canvas.dispatchEvent(new PointerEvent('pointerdown', { pointerId: 1 })), modules[0].turns"),
        before + 1, "a pointer on a disposed canvas runs no turn");
      assert.match(await evaluate("(() => { try { first.post({ kind: 'typed', text: 'draw' }); } catch (e) { return String(e); } })()"),
        /disposed/);
      assert.equal((await evaluate("records")).length, 9, "no callback runs after dispose");
      await evaluate("(async () => { window.second = await mountOne(); await second.post({ kind: 'typed', text: 'draw' }); })()");
      assert.deepEqual((await evaluate("records")).slice(9),
        [["input", true], ["input", false], ["svg", svgLength], ["svg", null]], "a second mount runs a fresh module");
      assert.equal(await evaluate("modules.length === 2 && devices.length === 2 && modules[1].turns"), 4,
        "the second mount has its own module and device, and ran start, light, resize and draw");
      // A ratio change reaches the module through the mount's matchMedia watch.
      assert.deepEqual(await evaluate("modules[1].ratios"), [1000]);
      await scale(2);
      await evaluate("lists.at(-1)?.dispatchEvent(new Event('change')), 0");
      await until(() => evaluate("modules[1].ratios.length === 2"))
        .catch(() => assert.fail("a devicePixelRatio change sends a resize turn"));
      assert.deepEqual(await evaluate("modules[1].ratios"), [1000, 2000],
        "a devicePixelRatio change to 2 sends a resize turn whose a is 2000");
      // A ratio change that keeps the drawing buffer's size, as browser zoom
      // on a canvas that fills its frame does, reaches the re-armed watch.
      await scale(2.001);
      await evaluate("lists.at(-1)?.dispatchEvent(new Event('change')), 0");
      await until(() => evaluate("modules[1].ratios.length === 3"))
        .catch(() => assert.fail("a devicePixelRatio change that keeps the buffer's size sends a resize turn"));
      assert.deepEqual(await evaluate("[modules[1].ratios, canvas.width, canvas.height]"), [[1000, 2000, 2001], 640, 480],
        "a devicePixelRatio change that keeps the buffer's size sends a resize turn and resizes no buffer");
      await evaluate("second.dispose()");
      await until(() => evaluate("devices[1].reason === 'destroyed'"));
      await call("Emulation.clearDeviceMetricsOverride");

      // A canvas holding another context is rejected before any device exists;
      // a setup step that throws once the device exists, or a module that fails
      // to load beside it, destroys it.
      const owned = await evaluate("devices.length");
      assert.equal(await evaluate(`(async () => { const c = document.createElement('canvas'); c.getContext('2d');
        try { await mountOn(c); return 'mounted'; } catch (e) { return String(e); } })()`),
        "Error: the canvas already has a context other than WebGPU");
      assert.equal(await evaluate("devices.length"), owned, "a rejected canvas requests no device");
      assert.equal(await evaluate("(async () => { window.breakPipeline = true; try { await mountOne(); return 'mounted'; } catch (e) { return String(e); } })()"),
        "Error: pipeline rejected");
      await until(() => evaluate(`devices[${owned}].reason === 'destroyed'`))
        .catch(() => assert.fail("a mount that fails after requesting its device destroys it"));
      const absent = await evaluate("devices.length");
      assert.match(await evaluate(`(async () => { window.moduleUrl = '/absent.wasm';
        try { await mountOne(); return 'mounted'; } catch (e) { return String(e); } finally { delete window.moduleUrl; } })()`),
        /^Error: \/absent\.wasm: 404\b/, "a module the server answers 404 rejects the mount with its URL and status");
      await until(() => evaluate(`devices[${absent}]?.reason === 'destroyed'`))
        .catch(() => assert.fail("a mount whose module fails to load destroys the device it requested"));

      // A fetch outstanding at dispose fails into no callback, and every
      // disposed viewport's module is then collected.
      const sent = () => requests.filter((path) => path === "/slow").length;
      await evaluate("(async () => { window.third = await mountOne(); })()");
      const heard = (await evaluate("records")).length;
      await evaluate("third.post({ kind: 'typed', text: 'fetch' }), 0");
      await until(() => sent() === 1);
      await evaluate(`third.dispose(); delete window.first; delete window.second; delete window.third;
        window.collected = modules.map((m) => new WeakRef(m)); modules.length = 0`);
      await until(async () => { await call("HeapProfiler.collectGarbage"); return evaluate("collected.every((w) => !w.deref())"); })
        .catch(async () => assert.fail(`disposed modules alive: ${await evaluate("JSON.stringify(collected.map((w) => !!w.deref()))")}`));
      assert.equal((await evaluate("records")).length, heard, "an aborted fetch reaches no callback");

      // A reply that arrives after dispose runs no turn.
      await evaluate("(async () => { window.ignoreAbort = true; window.fourth = await mountOne(); })()");
      await evaluate("window.late = fourth.post({ kind: 'typed', text: 'fetch' }), 0");
      await until(() => sent() === 2);
      const ran = await evaluate("fourth.dispose(), modules[0].turns");
      releaseSlow();
      await evaluate("late");
      assert.equal(await evaluate("modules[0].turns"), ran, "a late reply runs no turn");
      assert.equal((await evaluate("records")).length, heard + 3, "a late reply reaches no callback");

      // The module starts while a slow device is made, yet no callback reaches
      // the page before mount resolves: a caller's code after its await, which
      // holds the viewport, runs first, then the held calls in call order.
      const early = (await evaluate("records")).length;
      const loaded = await evaluate("modules.length");
      await evaluate(`(async () => { window.deviceDelay = 200;
        try { window.fifth = await mountOne(); records.push(['mounted']); } finally { delete window.deviceDelay; } })()`);
      await until(() => evaluate(`records.length >= ${early + 4}`));
      assert.deepEqual((await evaluate("records")).slice(early),
        [["mounted"], ["input", true], ["input", false], ["svg", svgLength]],
        "the callbacks made while the device is made arrive after mount resolves, in call order");
      const [count, turned] = await evaluate("atDevice");
      assert.ok(count === loaded + 1 && turned > 0, "the module started before its device arrived");
      await evaluate("fifth.dispose()");
      console.log("Headless Chrome: viewport mount, turns, load, focus, highlight, dispose, remount, rejected mounts, disposed replies and held callbacks passed");
    }
  } catch (error) {
    failure = error; throw error;
  } finally {
    try {
      releaseSlow();
      try { await stopGroup(headless, socket); await headless.child.exited; } finally {
        socket?.close();
        server.stop(true);
      }
    } catch (error) {
      if (!failure) throw error;
      console.error("Chrome teardown after the failed check:", error);
    }
  }
}
