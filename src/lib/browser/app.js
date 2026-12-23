// app.js - an MCP App's view (ext-apps, protocol "2026-01-26") of a Habu Wasm
// module, started by app.html's bootstrap with the page's id. A host keeps
// this page, so it holds only what does not change with a release; the view
// comes from the server each time it starts. It speaks JSON-RPC 2.0 with the
// host over window.parent.postMessage and takes messages only from
// window.parent:
//
//   start  ui/initialize {appInfo, appCapabilities, protocolVersion},
//          appCapabilities {availableDisplayModes: ["inline", "fullscreen"]},
//          the modes any view this page starts may ask for; on its result the
//          notification ui/notifications/initialized, then tools/call
//          {name: "view_code", arguments: {}}, whose result's _meta holds the
//          server's page id and the view's code, then view.js's start; the
//          page asks for no display mode itself
//   ask    a server's tool called with arguments {}: ask(name) resolves with
//          {kind, value}, kind
//            result   value the tool's result
//            refused  value an Error: an answer that asking again would only
//                     get again, a tool error (isError), a JSON-RPC error
//                     saying that the method or the tool does not exist
//                     (-32601, -32602), or one whose code is the server's
//                     HTTP refusal (400, 401, 403), as a host on MCP's
//                     TypeScript SDK gives it
//            failed   value an Error: no answer, or a failure that may pass,
//                     any other JSON-RPC error or request's rejection. MCP
//                     Apps names no code for a server its host cannot reach:
//                     a host on that SDK answers a gateway's HTTP status
//                     (502) or -32603, tab.js -32603
//   code   _meta {page, code, files}, code the id of the view's code
//          (MCP-APP:CODE-ID+), files each base64 by name; view.js is
//          imported from a blob: URL; a page id that is not this page's ends
//          start: the page is older than its server
//   view   view.js exports start(host), host {meta, files, request, ask,
//          restart, carried, initialized}: meta is the view_code result's
//          whole _meta, files its files, request(method, params) resolves
//          with the response message as request below does, or rejects when
//          none arrives in REQUEST_MS (view.js's rpc then rejects, which
//          turn.js answers its module as a transport failure, status 0 with
//          String(error)), ask is the page's own above, by which socket.js
//          asks for its session, restart(result, carried) starts the view
//          again from another view_code result, handing the new view carried,
//          carried is what restart was handed, null at the first start, and
//          initialized is ui/initialize's result as the host answered it, its
//          hostContext among it; start resolves with {notify(method,
//          paramsJSON), dispose()}
//   failure
//          a failure of asking, loading or mounting (a refused ask, a missing
//          file, an import's or view.js's start's failure, the older page)
//          is told to the model once, as ui/update-model-context of one text
//          block for the assistant, then shown in #text; a failure after
//          ui/resource-teardown is neither told nor shown
//   host notifications
//          each goes to notify(method, paramsJSON), in order, held until
//          view.js's start has resolved, and dropped once start has failed
//          or the view is torn down
//   ui/resource-teardown
//          disposes the started view, then answers {}; any other host
//          request is answered -32601
//   size   from the first time view.js's start resolves until
//          ui/resource-teardown, ui/notifications/size-changed {height},
//          height the document element's height in CSS pixels, rounded, at
//          once and on each change
//
// Start is a machine over phase, whose states are
//   starting  waiting for ui/initialize's result
//   asking    view_code is with the host
//   waiting   the last ask failed and its backoff runs, 1 s, doubling to 30 s:
//             #text says that the service is not answering and that the view
//             opens by itself, until view.js replaces it
//   resting   the backoff passed in a hidden page, which asks nothing until it
//             is shown; #text as in waiting
//   loading   view_code's result, or a restart's, is checked and view.js
//             imported
//   mounting  waiting for view.js's start
//   running   started; notifications are delivered
//   failed    start failed: shown, and told to the model unless starting failed
//   torn      ui/resource-teardown arrived
// starting goes to asking on initialize's result; asking to loading on a
// result and to waiting on a failed ask; waiting, once its backoff has passed,
// to asking, or to resting while the page is hidden; resting to asking once
// the page is shown; loading to mounting once the code is checked and view.js
// imported; mounting to running when start resolves, which delivers the held
// notifications. running goes to loading on restart, which is a no-op in any
// other state. A refused ask takes asking to failed, as any failure does
// loading or mounting; a failure in starting goes to failed and is only shown,
// by the bootstrap. Any state goes to torn on ui/resource-teardown. Each step
// after an await runs only while the phase is still the one it set, torn
// clears waiting's timer, and a start that resolves after torn is disposed at
// once.
const PROTOCOL = "2026-01-26";
const VERSION = "1";
const NOT_FOUND = -32601;
const CODE_TOOL = "view_code";
const REQUEST_MS = 60000; // a request's deadline, the MCP TypeScript SDK's default request timeout
// The errors that refuse an ask: no such method or tool, or the server's HTTP refusal.
const REFUSED = new Set([NOT_FOUND, -32602, 400, 401, 403]);
const FIRST_DELAY = 1000;
const LAST_DELAY = 30000;
const WAITING = "The service is not answering. This view opens by itself once it does.";

let lastId = 0;
const pending = new Map(); // a request's id -> its response's resolve and reject, and its deadline's timer

function post(message) {
  window.parent.postMessage({ jsonrpc: "2.0", ...message }, "*");
}

// Resolves with the response message, whether it holds a result or an error;
// rejects a response that holds neither or both, and rejects "<method>: no
// response in 60 s" when none arrives in REQUEST_MS, after which its entry is
// gone and received drops a late response.
function request(method, params) {
  const id = ++lastId;
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => {
      pending.delete(id);
      reject(new Error(`${method}: no response in ${REQUEST_MS / 1000} s`));
    }, REQUEST_MS);
    pending.set(id, { resolve, reject, timer });
    post({ id, method, params });
  });
}

async function call(method, params) {
  const r = await request(method, params);
  if ("error" in r) throw new Error(`${method}: ${JSON.stringify(r.error)}`);
  return r.result;
}

async function ask(name) {
  let r;
  try { r = await request("tools/call", { name, arguments: {} }); } catch (value) { return { kind: "failed", value }; }
  if ("error" in r)
    return { kind: REFUSED.has(r.error?.code) ? "refused" : "failed", value: new Error(String(r.error?.message)) };
  if (r.result?.isError) {
    const texts = (r.result.content ?? []).filter((c) => c.type === "text").map((c) => c.text);
    return { kind: "refused", value: new Error(texts.join(" ")) };
  }
  return { kind: "result", value: r.result };
}

const shown = document.querySelector("#text"); // app.html's own, where waiting and a failure are shown

let phase = "starting";
let pageId = ""; // this page's id, and its title, as start was given them
let title = "";
let delay = FIRST_DELAY; // waiting's next
let again = null; // waiting's timer
let view = null; // view.js's started view, while running
let initialized = null; // ui/initialize's result, handed to each view.js start
const held = []; // host notifications that arrived before start resolved
let height = -1; // the page's height last told to the host
const sizer = new ResizeObserver(sized);

// JSON-RPC 2.0 omits params when there are none: delivered as {}.
function deliver({ method, params }) {
  view.notify(method, JSON.stringify(params ?? {}));
}

function sized() {
  const h = Math.round(document.documentElement.getBoundingClientRect().height);
  if (h === height) return;
  height = h;
  post({ method: "ui/notifications/size-changed", params: { height } });
}

function teardown() {
  sizer.disconnect();
  clearTimeout(again);
  if (phase === "running") view.dispose();
  view = null;
  held.length = 0;
  phase = "torn";
}

function received({ source, data: m }) {
  if (source !== window.parent || m === null || typeof m !== "object" || m.jsonrpc !== "2.0") return;
  if (typeof m.method === "string" && "id" in m) {
    if (m.method === "ui/resource-teardown") {
      teardown();
      post({ id: m.id, result: {} });
    } else {
      post({ id: m.id, error: { code: NOT_FOUND, message: "Method not found" } });
    }
  } else if (typeof m.method === "string") {
    if (phase === "running") deliver(m);
    else if (phase !== "failed" && phase !== "torn") held.push(m);
  } else if (pending.has(m.id)) {
    const { resolve, reject, timer } = pending.get(m.id);
    clearTimeout(timer);
    pending.delete(m.id);
    if (("result" in m) === ("error" in m)) reject(new Error(`${m.id}: the message is not a JSON-RPC response`));
    else resolve(m);
  }
}

async function load(bytes) {
  const url = URL.createObjectURL(new Blob([bytes], { type: "text/javascript" }));
  try { return await import(url); } finally { URL.revokeObjectURL(url); }
}

// A failure of asking, loading or mounting: told to the model, then shown in #text.
function failed(title, text) {
  call("ui/update-model-context", { content: [{ type: "text",
    text: `${title}'s view could not start: ${text}`, annotations: { audience: ["assistant"] } }] })
    .catch((e) => console.error(e));
  document.body.replaceChildren(shown);
  shown.textContent = text;
  shown.className = "error";
}

// The server's page id is not this page's: its text is shown as it is.
class OlderPage extends Error {}

// view_code's result r, checked for this page: its files and view.js's bytes.
function code(r, id, title) {
  if (typeof r?._meta?.page !== "string")
    throw new Error(`${CODE_TOOL}: the result's _meta lacks page`);
  if (r._meta.page !== id)
    throw new OlderPage(`This view's page is older than ${title}'s server: ${title}'s app must be refreshed where it was installed; then open this view again.`);
  const { files } = r._meta;
  const coded = files?.["view.js"];
  if (typeof coded !== "string") throw new Error(`${CODE_TOOL}: the result's _meta lacks view.js`);
  return { files, bytes: Uint8Array.fromBase64(coded) };
}

// A failure of asking, loading or mounting, unless the phase has moved on.
function stopped(e) {
  if (phase !== "asking" && phase !== "loading" && phase !== "mounting") return;
  phase = "failed";
  held.length = 0;
  console.error(e);
  failed(title, e instanceof OlderPage ? e.message : String(e));
}

// loading, from view_code's result r, then mounting, then running.
async function mount(r, carried) {
  const { files, bytes } = code(r, pageId, title);
  const module = await load(bytes);
  if (phase !== "loading") return;
  phase = "mounting";
  const started = await module.start({ meta: r._meta, files, request, ask, restart, carried, initialized });
  if (phase !== "mounting") {
    started.dispose();
    return;
  }
  phase = "running";
  view = started;
  sizer.observe(document.documentElement, { box: "border-box" });
  sized();
  for (const m of held.splice(0)) deliver(m);
}

async function asking() {
  phase = "asking";
  const { kind, value } = await ask(CODE_TOOL);
  if (phase !== "asking") return;
  if (kind === "failed") { waiting(value); return; }
  if (kind === "refused") { stopped(new Error(`${CODE_TOOL}: ${value.message}`)); return; }
  phase = "loading";
  try { await mount(value, null); } catch (e) { stopped(e); }
}

function waiting(e) {
  phase = "waiting";
  console.error(e);
  shown.textContent = WAITING;
  again = setTimeout(waited, delay);
  delay = Math.min(delay * 2, LAST_DELAY);
}

// waiting's backoff passed.
function waited() {
  if (document.visibilityState === "hidden") phase = "resting";
  else asking();
}

function seen() {
  if (phase === "resting" && document.visibilityState !== "hidden") asking();
}

// running goes to loading: the view is disposed and mounted again from result.
async function restart(result, carried) {
  if (phase !== "running") return;
  phase = "loading";
  const old = view;
  view = null;
  try {
    old.dispose();
    await mount(result, carried);
  } catch (e) {
    stopped(e);
  }
}

export async function start(id) {
  window.addEventListener("message", received);
  document.addEventListener("visibilitychange", seen);
  pageId = id;
  title = document.querySelector("title").textContent;
  try {
    initialized = await call("ui/initialize", {
      appInfo: { name: title, version: VERSION },
      appCapabilities: { availableDisplayModes: ["inline", "fullscreen"] },
      protocolVersion: PROTOCOL,
    });
  } catch (e) {
    if (phase !== "starting") return;
    phase = "failed";
    held.length = 0;
    throw e; // the bootstrap shows it
  }
  if (phase !== "starting") return;
  post({ method: "ui/notifications/initialized" });
  await asking();
}
