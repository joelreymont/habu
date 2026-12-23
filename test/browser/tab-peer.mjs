// A foreign browser peer standing in for a server that hosts an MCP App in a
// browser tab, not a Habu build driver. DIR holds tab.html, composed by
// MCP-APP:TAB-PAGE+ from URI, RELAY, TOOL and ARGS, and app.html, composed by
// MCP-APP:PAGE+ with the title TITLE, whose page id is PAGE-ID; DIR receives
// chrome.log. The peer serves tab.html at /tab and plays the relay at RELAY:
// resources/read of URI answers app.html, view_code answers PAGE-ID and a
// view.js of the peer's, TOOL answers its result, echo answers its arguments
// as text, key and ui/update-model-context are recorded and answered {}, down
// is answered 502, as by a proxy whose server is stopped, as every tools/call
// is while stopped is set, and
// wait is held until the test answers it. The peer's view.js records the
// tool's input and calls key with each keydown its page receives; once the tool's result reaches it, it asks for full screen, calls down, submits
// a form, sends the tool's input and result, the host context, those two answers
// and whether the form's submit event fired in an echo, tells the model the
// echo's answer and calls wait.
// Headless Chrome then checks that the tab reads URI over RELAY, calls TOOL
// with ARGS, takes the app page's title, and runs the view in an opaque
// origin with WebGPU; that the view receives the tool's input and result and
// the host context and display mode the tab answers, and the error the tab
// answers down with, running on; that a form's submit
// event fires in it, that the echo reaches the relay and its answer comes back,
// as the context update that carries it shows; that a key pressed with no
// click after the mount reaches the view; that a 401 answering wait
// reloads the page once, which runs the view again; that TOOL answered -32602 is
// called once and its error shown in the view's place; that a page whose TOOL
// and view_code are answered 502 keeps its view, calls TOOL again and gives the
// view its result once the server is back; and that a 401 in a page
// a 401 reloaded, before any relay answer there succeeded, is shown and not
// reloaded.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { devtoolsPort, launch, stopGroup, until } from "../../src/lib/browser/chrome.mjs";

const [dir, pageId, title, uri, relayUrl, tool, argsText, flag, chrome] = process.argv.slice(2);
if (!chrome || flag !== "--chrome")
  throw new Error("usage: bun test/browser/tab-peer.mjs DIR PAGE-ID TITLE URI RELAY TOOL ARGS --chrome EXECUTABLE");
const tab = readFileSync(join(dir, "tab.html"));
const app = readFileSync(join(dir, "app.html"), "utf8");
const args = JSON.parse(argsText);
const target = new URL(relayUrl, "http://127.0.0.1/");
const RESULT = { content: [{ type: "text", text: "part shown" }], structuredContent: { part: "Zürich ✓" } };
const CONTEXT = { displayMode: "fullscreen", availableDisplayModes: ["fullscreen"] };
const VIEW = `let input = null;
export async function start(host) {
  document.addEventListener("keydown", (e) => host.request("tools/call", { name: "key", arguments: { key: e.key } }));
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
  await host.request("tools/call", { name: "wait", arguments: {} });
}`;

// Each POST lands in log with the count of page loads before it; held is
// wait's answer while wait is held; while deny is set every POST is 401.
const relay = { loads: 0, log: [], held: null, deny: false, stopped: false, toolless: false, paths: [] };
const response = (m, result) => Response.json({ jsonrpc: "2.0", id: m.id, result });
const unauthorized = () => new Response("signed out", { status: 401 });

function answer(m) {
  const { method, params } = m;
  if (method === "resources/read" && params.uri === uri)
    return response(m, { contents: [{ uri, mimeType: "text/html;profile=mcp-app", text: app }] });
  if (method === "ui/update-model-context" || (method === "tools/call" && params.name === "key")) return response(m, {});
  if (method === "tools/call" && relay.stopped) return new Response("no server", { status: 502 });
  if (method !== "tools/call")
    return Response.json({ jsonrpc: "2.0", id: m.id, error: { code: -32601, message: "Method not found" } });
  if (params.name === "view_code")
    return response(m, { content: [], _meta: { page: pageId, files: { "view.js": Buffer.from(VIEW).toString("base64") } } });
  if (params.name === tool && !relay.toolless) return response(m, RESULT);
  if (params.name === "echo") return response(m, { content: [{ type: "text", text: `echo ${JSON.stringify(params.arguments)}` }] });
  if (params.name === "down") return new Response("no server", { status: 502 });
  if (params.name === "wait") return new Promise((resolve) => { relay.held = resolve; });
  return Response.json({ jsonrpc: "2.0", id: m.id, error: { code: -32602, message: `no tool ${params.name}` } });
}

const server = Bun.serve({ hostname: "127.0.0.1", port: 0, async fetch(request) {
  const url = new URL(request.url);
  if (request.method === "GET" && url.pathname === "/tab") {
    relay.loads++;
    return new Response(tab, { headers: { "Content-Type": "text/html; charset=utf-8" } });
  }
  if (request.method === "POST" && url.pathname === target.pathname) {
    relay.paths.push(url.search);
    const m = await request.json();
    relay.log.push({ load: relay.loads, m, at: performance.now() });
    return relay.deny ? unauthorized() : answer(m);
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

  // A key pressed with no click after the mount reaches the view: the tab
  // focused its frame. CDP delivers a key to the page's focused frame.
  for (const type of ["keyDown", "keyUp"])
    await call("Input.dispatchKeyEvent", { type, key: "1", code: "Digit1", text: type === "keyDown" ? "1" : undefined,
      windowsVirtualKeyCode: 49 });
  const keyed = () => named(relay.log.filter((l) => l.load === 1).map((l) => l.m), "key");
  await until(() => keyed().length > 0).catch((error) => {
    throw new Error("a key pressed after the mount, with no click, did not reach the view's keydown", { cause: error });
  });
  assert.deepEqual(keyed().map((m) => m.params.arguments), [{ key: "1" }], "the view receives the key once");
  console.log("Headless Chrome: tab: a key pressed with no click reached the view");

  // A 401 answering wait reloads the page once; the reload runs the view again.
  const lapse = () => { const held = relay.held; relay.held = null; held(unauthorized()); };
  lapse();
  const second = await loaded(2);
  assert.deepEqual(second.map((m) => m.params?.name ?? m.method).sort(), first.map((m) => m.params?.name ?? m.method).sort(),
    "the reloaded page runs the view again");
  console.log("Headless Chrome: tab: a 401 reloaded the page, which ran the view again");

  // A server without the stated tool.
  const reopen = async () => {
    relay.held = null;
    await call("Page.navigate", { url: `http://127.0.0.1:${server.port}/tab` });
  };
  const toolCalls = () => relay.log.filter((l) => l.load === relay.loads && l.m.params?.name === tool);
  relay.toolless = true;
  await reopen();
  const toolless = `tools/call: {"code":-32602,"message":"no tool ${tool}"}`;
  await until(async () => await text() === toolless).catch(async (error) => {
    throw new Error(`#text is ${JSON.stringify(await text())}, not ${JSON.stringify(toolless)}`, { cause: error });
  });
  assert.deepEqual([toolCalls().length, await evaluate("document.querySelector('iframe')")], [1, null],
    "a stated tool the server lacks is called once and its error takes the view's place");
  relay.toolless = false;
  console.log(`Headless Chrome: tab: a stated tool the server lacks is shown: ${toolless}`);

  // The server stops as the tab opens and comes back.
  relay.stopped = true;
  await reopen();
  await until(() => relay.loads === 4 && toolCalls().length === 2).catch(async (error) => {
    throw new Error(`the stated tool was called ${toolCalls().length} times: #text ${JSON.stringify(await text())}`, { cause: error });
  });
  relay.stopped = false;
  const back = await loaded(4);
  const gaps = toolCalls().map(({ at }, i, all) => Math.round(at - all[i - 1]?.at)).slice(1);
  assert.ok(gaps.length === 2 && gaps[0] >= 1000 && gaps[1] >= 2000, `the stated tool is called again after ${gaps.join(" ms, then ")} ms, not 1 s, then 2 s`);
  assert.deepEqual(named(back, "echo").map((m) => m.params.arguments), [echo.params.arguments],
    "the view kept through the stop runs and receives the tool's input and result");
  console.log(`Headless Chrome: tab: a server stopped as the tab opened leaves the view, whose tool is called again after ${gaps.join(" ms, then ")} ms`);

  // Every POST answered 401: the reload's first is shown, not reloaded again.
  relay.deny = true;
  lapse();
  const shown = "resources/read: the relay answered 401 again after the page reloaded to sign in: open the page's link again";
  await until(async () => await text() === shown).catch(async (error) => {
    throw new Error(`#text is ${JSON.stringify(await text())}, not ${JSON.stringify(shown)}, after ${relay.loads} loads`, { cause: error });
  });
  assert.equal(relay.loads, 5, "a 401 in a page a 401 reloaded is shown, not reloaded");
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
