// A foreign browser peer standing in for a server that hosts an MCP App in a
// browser tab, not a Habu build driver. DIR holds tab.html, composed by
// MCP-APP:TAB-PAGE+ from URI, RELAY, TOOL and ARGS, and app.html, composed by
// MCP-APP:PAGE+ with the title TITLE, whose page id is PAGE-ID; DIR receives
// chrome.log. The peer serves tab.html at /tab, its relay URL carrying the
// session now held, and plays the relay at RELAY, a POST whose URL carries
// another session answered 401:
// resources/read of URI answers app.html, view_code answers PAGE-ID and a
// view.js of the peer's, TOOL answers its result, echo answers its arguments
// as text, key, click and ui/update-model-context are recorded and answered {}, down
// is answered 502, as by a proxy whose server is stopped, and
// wait is held until the test answers it. The peer's view.js records the
// tool's input and calls key with each keydown its page receives and click with the x of
// each pointerdown, again until it is answered, numbering its asks; once the
// tool's result reaches it, it asks for full screen, calls down, submits
// a form, sends the tool's input and result, the host context, those two answers
// and whether the form's submit event fired in an echo, tells the model the
// echo's answer, calls wait and tells the model wait's answer.
// Headless Chrome then checks that the tab reads URI over RELAY, calls TOOL
// with ARGS, takes the app page's title, and runs the view in an opaque
// origin with WebGPU; that the view receives the tool's input and result and
// the host context and display mode the tab answers, and the error the tab
// answers down with, running on; that a form's submit
// event fires in it, that the echo reaches the relay and its answer comes back,
// as the context update that carries it shows; that three keys
// pressed with no click after the mount, a renewal and a reload each reach the
// view; that three requests answered 401 at
// once share one GET of the page, and one answered 401 after it asks for none,
// each made once more on the page's new relay URL with the app page kept; that
// a request whose GET is cut off or answered 502 fails and is never made again,
// the app page kept, and the view's next one GETs the page again; that a
// GET redirected to a sign-in, and a 401 after a renewal, each reload the page
// once, which runs the view again; that TOOL answered -32602 is
// called once and its error shown in the view's place; that a request of the
// tab's own that failed is made again until it is answered, and the view then
// runs as the first did: with every POST answered 502, the tab reads the app
// page again and says that the service is not answering; with every tools/call,
// it keeps its view and says nothing itself; with TOOL alone answered -32603, it
// says why above the view, and no more once TOOL is answered; and that a 401 after a renewal in a
// page such a 401 reloaded, before any relay answer there succeeded, is shown
// and not reloaded.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { devtoolsPort, launch, stopGroup, until } from "../../src/lib/browser/chrome.mjs";

const [dir, pageId, title, uri, relayUrl, tool, argsText, flag, chrome] = process.argv.slice(2);
if (!chrome || flag !== "--chrome")
  throw new Error("usage: bun test/browser/tab-peer.mjs DIR PAGE-ID TITLE URI RELAY TOOL ARGS --chrome EXECUTABLE");
const tab = readFileSync(join(dir, "tab.html"), "utf8");
const app = readFileSync(join(dir, "app.html"), "utf8");
const args = JSON.parse(argsText);
const target = new URL(relayUrl, "http://127.0.0.1/");
const RESULT = { content: [{ type: "text", text: "part shown" }], structuredContent: { part: "Zürich ✓" } };
const CONTEXT = { displayMode: "fullscreen", availableDisplayModes: ["fullscreen"] };
const VIEW = `let input = null;
export async function start(host) {
  document.addEventListener("keydown", (e) => host.request("tools/call", { name: "key", arguments: { key: e.key } }));
  document.addEventListener("pointerdown", async (e) => {
    for (let ask = 0, r = null; r === null || "error" in r; ask++)
      r = await host.request("tools/call", { name: "click", arguments: { x: e.clientX, ask } });
  });
  return { notify(method, params) {
      if (method === "ui/notifications/tool-input") input = JSON.parse(params);
      if (method === "ui/notifications/tool-result") told(host, JSON.parse(params));
    },
    dispose() {} };
}
function submitted() {
  const form = document.body.appendChild(document.createElement("form"));
  let fired = false;
  form.addEventListener("submit", (e) => { e.preventDefault(); fired = true; });
  form.requestSubmit();
  form.remove();
  return fired;
}
async function told(host, result) {
  const gpu = (await navigator.gpu?.requestAdapter()) != null;
  const mode = await host.request("ui/request-display-mode", { mode: "fullscreen" });
  const down = await host.request("tools/call", { name: "down", arguments: {} });
  const form = submitted();
  const echoed = await host.request("tools/call", { name: "echo", arguments: { input, result,
    context: host.initialized.hostContext, mode: mode.result, down: down.error, form, gpu, origin } });
  await host.request("ui/update-model-context", { content: [{ type: "text", text: echoed.result.content[0].text }] });
  const waited = await host.request("tools/call", { name: "wait", arguments: {} });
  await host.request("ui/update-model-context", { content: [{ type: "text", text: waited.result.content[0].text }] });
}`;

// Each POST lands in log with the count of page loads before it, its time and
// whether its session was held; failing, when set, gives a POST's answer or
// undefined; held is wait's answer while wait is held; session is the number
// of the session now held; while deny is set every POST is 401. gets holds the
// time of each GET of the page by the page itself, which renewal, when set,
// answers.
const relay = { loads: 0, log: [], held: null, session: 1, deny: false, failing: null, paths: [], gets: [], renewal: null };
const SESSION = "session=s&apos;"; // in tab.html, before the session's number, 1
assert.ok(tab.includes(`${SESSION}1&amp;`), "tab.html states the relay URL's session");
const paged = (session) => new Response(tab.replace(`${SESSION}1`, SESSION + session),
  { headers: { "Content-Type": "text/html; charset=utf-8" } });
const faulted = (m, code, message) => Response.json({ jsonrpc: "2.0", id: m.id, error: { code, message } });
const gateway = () => new Response("no server", { status: 502 });
const response = (m, result) => Response.json({ jsonrpc: "2.0", id: m.id, result });
const unauthorized = () => new Response("signed out", { status: 401 });

function answer(m) {
  const { method, params } = m;
  if (method === "resources/read" && params.uri === uri)
    return response(m, { contents: [{ uri, mimeType: "text/html;profile=mcp-app", text: app }] });
  if (method === "ui/update-model-context" || (method === "tools/call" && (params.name === "key" || params.name === "click"))) return response(m, {});
  if (method !== "tools/call")
    return Response.json({ jsonrpc: "2.0", id: m.id, error: { code: -32601, message: "Method not found" } });
  if (params.name === "view_code")
    return response(m, { content: [], _meta: { page: pageId, files: { "view.js": Buffer.from(VIEW).toString("base64") } } });
  if (params.name === tool) return response(m, RESULT);
  if (params.name === "echo") return response(m, { content: [{ type: "text", text: `echo ${JSON.stringify(params.arguments)}` }] });
  if (params.name === "down") return new Response("no server", { status: 502 });
  if (params.name === "wait") return new Promise((resolve) => { relay.held = resolve; });
  return Response.json({ jsonrpc: "2.0", id: m.id, error: { code: -32602, message: `no tool ${params.name}` } });
}

const server = Bun.serve({ hostname: "127.0.0.1", port: 0, async fetch(request) {
  const url = new URL(request.url);
  if (request.method === "GET" && url.pathname === "/tab") {
    if (request.headers.get("Sec-Fetch-Dest") === "empty") {
      relay.gets.push(performance.now());
      return await relay.renewal?.() ?? paged(relay.session);
    }
    relay.loads++;
    return paged(relay.session);
  }
  if (request.method === "POST" && url.pathname === target.pathname) {
    relay.paths.push(url.search);
    const m = await request.json();
    const admitted = !relay.deny && url.searchParams.get("session") === `s'${relay.session}`;
    relay.log.push({ load: relay.loads, m, at: performance.now(), admitted });
    return admitted ? relay.failing?.(m) ?? answer(m) : unauthorized();
  }
  return new Response("not found", { status: 404 });
} });

const chromeLog = join(dir, "chrome.log");
const headless = launch(chrome, chromeLog);
let socket, failure;
try {
  const port = await devtoolsPort(headless.child, join(headless.dir, "DevToolsActivePort"), chromeLog);
  const page = await (await fetch(`http://127.0.0.1:${port}/json/new?about:blank`, { method: "PUT" })).json();
  socket = new WebSocket(page.webSocketDebuggerUrl);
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
  const text = () => evaluate("document.querySelector('#text')?.textContent ?? null");
  // The messages of the given load, once its wait is held.
  const loaded = async (load) => {
    await until(() => relay.held !== null && relay.loads === load).catch(async (error) => {
      throw new Error(`load ${load} of ${relay.loads} did not reach wait: #text ${JSON.stringify(await text())}, ` +
        `relay ${JSON.stringify(relay.log.map(({ load, m }) => [load, m.method, m.params?.name]))}`, { cause: error });
    });
    return relay.log.filter((l) => l.load === load).map((l) => l.m);
  };
  const named = (ms, name) => ms.filter((m) => m.method === "tools/call" && m.params.name === name);
  await call("Page.enable");
  await call("Page.navigate", { url: `http://127.0.0.1:${server.port}/tab` });

  const first = await loaded(1);
  const want = new URLSearchParams(target.search);
  assert.ok(relay.paths.every((s) => new URLSearchParams(s).toString() === want.toString()),
    `every POST is to the relay URL's query ${want}: ${JSON.stringify(relay.paths)}`);
  assert.deepEqual(first.filter((m) => m.method === "resources/read").map((m) => m.params), [{ uri }],
    "the app page is read once, by its URI");
  assert.deepEqual(named(first, tool).map((m) => m.params.arguments), [args], "the stated tool is called once, with its arguments");
  assert.equal(named(first, "view_code").length, 1, "the view's view_code reaches the relay");
  assert.equal(await evaluate("document.title"), title, "the tab takes the app page's title");
  const [echo] = named(first, "echo");
  assert.deepEqual(echo?.params.arguments, { input: { arguments: args }, result: RESULT, context: CONTEXT,
    mode: { mode: "fullscreen" }, down: { code: -32603, message: "tools/call: the relay answered 502: no server" }, form: true, gpu: true, origin: "null" },
    "the view receives the tool's input and result, the host context, full screen, a failed relay's error, a form's submit, WebGPU, an opaque origin");
  const told = first.filter((m) => m.method === "ui/update-model-context");
  assert.deepEqual(told.map((m) => m.params), [{ content: [{ type: "text", text: `echo ${JSON.stringify(echo.params.arguments)}` }] }],
    "the echo's answer comes back to the view, which tells it to the model through the relay");
  assert.deepEqual(first.map((m) => m.method).filter((m) => m.startsWith("ui/")), ["ui/update-model-context"],
    "the tab answers ui/initialize and ui/request-display-mode itself");
  console.log(`Headless Chrome: tab: relayed ${first.map((m) => m.params?.name ?? m.method).join(", ")}`);

  // Keys pressed with no click reach the view of the page now loaded: the tab
  // gave its frame the focus. CDP delivers a key to the page's focused frame.
  // Three keys, since a tab that lost the focus can still pass on the first.
  const typed = async (after) => {
    const [before, keys] = [relay.log.length, ["1", "2", "3"]];
    for (const key of keys) for (const type of ["keyDown", "keyUp"])
      await call("Input.dispatchKeyEvent", { type, key, code: `Digit${key}`, text: type === "keyDown" ? key : undefined,
        windowsVirtualKeyCode: key.charCodeAt(0) });
    const keyed = () => named(relay.log.slice(before).filter((l) => l.admitted).map((l) => l.m), "key").map((m) => m.params.arguments.key);
    await until(() => keyed().length >= keys.length).catch((error) => {
      throw new Error(`of the keys ${keys} pressed after ${after}, with no click, the view received ${JSON.stringify(keyed())}`, { cause: error });
    });
    // Each key is a POST of its own, so they may arrive in any order.
    assert.deepEqual(keyed().sort(), keys, `the view receives each key pressed after ${after} once`);
    console.log(`Headless Chrome: tab: keys pressed with no click after ${after} reached the view`);
  };
  await typed("the mount");

  // Ends the session, answers the page's own GETs by renewal and clicks at
  // each x, a request of the view's; then, once done, checks that each was
  // answered 401 and that the page asked for itself gets times, and answers the
  // requests made after those.
  const clicked = (admitted) => relay.log.filter((l) => l.m.params?.name === "click" && l.admitted === admitted)
    .map((l) => l.m.params.arguments.x);
  const lapse = async (xs, renewal, done, gets) => {
    relay.session++;
    relay.renewal = renewal;
    relay.gets = [];
    const [before, load] = [relay.log.length, relay.loads];
    for (const x of xs) for (const type of ["mousePressed", "mouseReleased"])
      await call("Input.dispatchMouseEvent", { type, x, y: 100, button: "left", clickCount: 1 });
    await until(done).catch(async (error) => {
      throw new Error(`clicks ${xs}, ${relay.gets.length} GETs, load ${relay.loads}: #text ${JSON.stringify(await text())}, ` +
        `relay ${JSON.stringify(relay.log.slice(before).map((l) => [l.load, l.m.params?.name ?? l.m.method, l.admitted]))}`, { cause: error });
    });
    const asked = relay.log.slice(before).filter((l) => l.load === load);
    assert.deepEqual(asked.filter((l) => !l.admitted).slice(0, xs.length).map((l) => l.m.params.arguments.x).sort(), xs, "each request is answered 401");
    assert.equal(relay.gets.length, gets, `the page asks for itself ${gets} times`);
    return asked.slice(xs.length).map((l) => l.m.params.arguments.x);
  };
  const kept = async (what) => {
    assert.deepEqual([relay.loads, await evaluate("document.querySelector('iframe') === window.mounted"), await text(),
      relay.log.filter((l) => l.m.params?.name === "view_code").length], [1, true, null, 1], `${what} keeps the app page as it was`);
  };
  await evaluate("window.mounted = document.querySelector('iframe'); null");

  // The GET is answered once the three requests got their 401.
  const three = [20, 30, 40];
  const again = await lapse(three, async () => { await until(() => clicked(false).length === 3); }, () => clicked(true).length === 3, 1);
  assert.deepEqual(again.sort(), three, "each request is made once more");
  await kept("a renewal");
  await typed("a renewal");
  console.log("Headless Chrome: tab: three requests answered 401 shared one GET, each made once more, the view kept");

  // wait, made before that renewal, answered 401 after it.
  const waited = { content: [{ type: "text", text: "waited" }] };
  const answerWait = async (response) => {
    await until(() => relay.held !== null);
    const held = relay.held;
    relay.held = null;
    held(response);
  };
  await answerWait(unauthorized());
  await until(() => relay.held !== null);
  const wait = relay.log.at(-1);
  assert.deepEqual([wait.m.params.name, wait.admitted, relay.gets.length], ["wait", true, 1],
    "a request made before a renewal and answered 401 after it is made again with no GET");
  await answerWait(response(wait.m, waited));
  await until(() => relay.log.at(-1).m.method === "ui/update-model-context");
  assert.deepEqual(relay.log.at(-1).m.params, waited, "the view receives the answer of the request made again");
  await kept("a 401 after a renewal of another's");
  console.log("Headless Chrome: tab: a 401 that came after the renewal was made again with no GET, and its answer reached the view");

  // The GET's answer cut off, then a 502, then the page, each to an ask of the view's.
  const cut = () => new Response(new ReadableStream({ async start(c) {
    c.enqueue(new TextEncoder().encode("<!doctype html>")); await Bun.sleep(50); c.error(); } }));
  const downs = [cut, gateway];
  assert.deepEqual(await lapse([50], () => downs.shift()?.(), () => clicked(true).includes(50), 3), [50, 50, 50],
    "the view asks until it is answered, and only its last request is made once more");
  assert.deepEqual(relay.log.filter((l) => l.m.params?.name === "click" && l.m.params.arguments.x === 50)
    .map((l) => [l.m.params.arguments.ask, l.admitted]), [[0, false], [1, false], [2, false], [2, true]],
    "a request whose GET nothing answered is never made again");
  await kept("a server down during the renewal");
  console.log("Headless Chrome: tab: a request whose GET nothing answered failed and was not made again, the view kept");

  // The page reloaded runs the view again.
  const names = (ms) => ms.map((m) => m.params?.name ?? m.method).sort();
  const reloads = async (load, x, renewal, again) => {
    assert.deepEqual(await lapse([x], renewal, () => relay.loads === load, 1), again, "the request is made once more only on a renewed URL");
    assert.deepEqual(names(await loaded(load)), names(first), "the reloaded page runs the view again");
    assert.deepEqual([relay.loads, relay.gets.length], [load, 1], "the page is reloaded once");
    await typed("a reload");
  };
  await reloads(2, 60, () => new Response(null, { status: 302, headers: { Location: "/signin" } }), []);
  console.log("Headless Chrome: tab: a GET redirected to a sign-in reloaded the page once, which ran the view again");
  relay.held = null;
  await reloads(3, 70, () => paged(relay.session - 1), [70]);
  console.log("Headless Chrome: tab: a 401 after the renewal reloaded the page once, which ran the view again");
  relay.renewal = null;

  // Opens the tab anew, its POSTs answered by failing.
  const reopen = async (failing) => {
    relay.held = null;
    relay.failing = failing;
    await call("Page.navigate", { url: `http://127.0.0.1:${server.port}/tab` });
  };
  const shows = (want) => until(async () => await text() === want).catch(async (error) => {
    throw new Error(`#text is ${JSON.stringify(await text())}, not ${JSON.stringify(want)}`, { cause: error });
  });
  const isTool = (m) => m.params?.name === tool;
  const toolCalls = () => relay.log.filter((l) => l.load === relay.loads && isTool(l.m));

  // A server without the stated tool.
  const toolless = `Unknown tool: ${tool}`;
  await reopen((m) => isTool(m) ? faulted(m, -32602, toolless) : undefined);
  await shows(toolless);
  assert.deepEqual([toolCalls().length, await evaluate("document.querySelector('iframe')")], [1, null],
    "a stated tool the server lacks is called once and its error takes the view's place");
  console.log(`Headless Chrome: tab: a stated tool the server lacks is shown: ${toolless}`);

  // The tab's own request, one that asked picks, fails twice by failing, the tab
  // showing want; then it is answered and the view runs as the first did.
  const outage = async (load, asked, failing, want) => {
    const asks = () => relay.log.filter((l) => l.load === load && asked(l.m)).map((l) => l.at);
    await reopen(failing);
    await until(() => asks().length === 2).catch(async (error) => {
      throw new Error(`load ${load}'s request was made ${asks().length} times: #text ${JSON.stringify(await text())}`, { cause: error });
    });
    await shows(want);
    const framed = await evaluate("document.querySelector('iframe') !== null");
    relay.failing = null;
    const ms = await loaded(load);
    const gaps = asks().map((at, i, all) => Math.round(at - all[i - 1])).slice(1);
    assert.ok(gaps.length === 2 && gaps[0] >= 1000 && gaps[1] >= 2000, `the request is made again after ${gaps.join(" ms, then ")} ms, not 1 s, then 2 s`);
    assert.deepEqual(named(ms, "echo").map((m) => m.params.arguments), [echo.params.arguments], "the view receives the tool's input and result");
    assert.equal(await text(), null, "nothing of the failure is shown once the request is answered");
    console.log(`Headless Chrome: tab: load ${load} failed twice showing ${JSON.stringify(want)}, asked again after ${gaps.join(" ms, then ")} ms, and its view ran`);
    return { framed, ms };
  };
  const down = "The service is not answering. This view opens by itself once it does.";
  await outage(5, (m) => m.method === "resources/read", gateway, down);
  const stopped = await outage(6, isTool, (m) => m.method === "tools/call" ? gateway() : undefined, null);
  assert.ok(stopped.framed, "a server that stops as the tab opens leaves the view");
  const why = "E-STORE: the store is closed";
  const faulty = await outage(7, isTool, (m) => isTool(m) ? faulted(m, -32603, why) : undefined,
    `This view could not be loaded. The page keeps trying by itself. The server's reason: ${why}`);
  assert.ok(faulty.framed && named(faulty.ms, "view_code").length === 1, "the view stays, not loaded again, under the reason");

  // Every POST answered 401: the reload's read, made again after a renewal, is
  // shown, not reloaded again.
  relay.deny = true;
  await answerWait(unauthorized());
  const shown = "resources/read: the relay answered 401 again after the page reloaded to sign in: open the page's link again";
  // The reloaded page's POST: before it, the reload may end a read of #text.
  await until(() => relay.log.some((l) => l.load === 8));
  await shows(shown);
  assert.equal(relay.loads, 8, "a 401 in a page a 401 reloaded is shown, not reloaded");
  assert.equal(await text(), shown, "the failure stays shown");
  console.log(`Headless Chrome: tab: a 401 after a 401's reload is shown: ${shown}`);
} catch (error) {
  failure = error; throw error;
} finally {
  try {
    try { await stopGroup(headless, socket); await headless.child.exited; } finally {
      socket?.close();
      server.stop(true);
    }
  } catch (error) {
    if (!failure) throw error;
    console.error("Chrome teardown after the failed check:", error);
  }
}
