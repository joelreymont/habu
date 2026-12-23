// tab.js - an MCP Apps host (ext-apps, protocol "2026-01-26") in a browser
// tab, for a client that renders no MCP App. MCP-APP:TAB-PAGE+ lays it in a
// page, inline, after a body whose data attributes state the app page's
// ui:// URI (data-uri), the relay URL (data-relay), a tool's name
// (data-tool) and its arguments, a JSON object's text (data-arguments). The
// relay takes one JSON-RPC 2.0 request per POST, the request as the body,
// and answers 200 with its response, or 401 once the page's sign-in is no
// longer held. The page speaks JSON-RPC 2.0 with the app page, mounted in an
// iframe, over postMessage, and takes messages only from that iframe's
// window:
//
//   read     resources/read {uri} over the relay; the first content's text,
//            or its blob decoded as UTF-8, is the app page, mounted as the
//            iframe's srcdoc, sandboxed with allow-scripts and allow-forms,
//            and its title becomes the page's. allow-forms lets a form's
//            submit event fire, which a view's field sends its text on.
//            Without allow-same-origin the app page runs in an opaque origin
//            and cannot reach this page's document, cookies or relay, which
//            would give it the sign-in; a view needs none of them, since this
//            page relays its requests and its socket is a URL it is told. The
//            srcdoc inherits this page's Content-Security-Policy.
//   ui/initialize
//            answered here: {protocolVersion, hostInfo, hostCapabilities,
//            hostContext}, hostContext {displayMode: "fullscreen",
//            availableDisplayModes: ["fullscreen"]}: the tab is the view's
//            whole window
//   ui/notifications/initialized
//            the first one posts ui/notifications/tool-input {arguments},
//            calls tools/call {name, arguments}, the stated tool, over the
//            relay and posts its result as ui/notifications/tool-result. A
//            call that failed, by app.js's reading of an ask, is made again
//            after 1 s, doubling to 30 s, and by a hidden page once it is
//            shown; the view meanwhile runs and says itself what it lacks.
//            Each load of the page calls the tool, so the tool must be one
//            that may be called again
//   ui/request-display-mode
//            answered {mode: "fullscreen"}, a tab's one mode
//   relayed  tools/call and ui/update-model-context are POSTed to the relay
//            as the iframe sent them, and the relay's response is posted back
//            under the iframe's id; a POST that fails, or an answer other
//            than 401 that is not 200 with the request's response, is
//            answered -32603 with that failure's text, so a view outlives a
//            server that is down for a while and asks it again itself
//   other    any other request is answered -32601; any other notification,
//            ui/notifications/size-changed among them, is dropped
//   401      a relay answer 401 reloads the page, whose load signs in
//            again, unless the page is rereading: then it is a failure, so a
//            sign-in that keeps lapsing never reloads in a loop.
//            sessionStorage carries the reload's mark to the next load, which
//            reads and removes it.
//   failure  of the page's own read, a relay answer other than 200 or 401, a
//            POST that fails, an answer that is not the request's JSON-RPC
//            response or an error; of the stated tool's call, a refusal by
//            app.js's reading of an ask, but a tool error, which is a result
//            the view is posted: a JSON-RPC error -32601 or -32602, or a relay
//            answer 400 or 403; or arguments that are not a JSON object: the
//            iframe is removed and the failure shown in #text
//
// The page is a machine over phase, whose states are
//   reading    resources/read is with the relay
//   rereading  reading, in a page a 401 reloaded
//   mounted    the iframe runs and has the keyboard's focus, which it takes
//              once it is in the page, so the app page's keys work with no
//              click first; its requests are answered or relayed
//   calling    the stated tool's call is with the relay
//   waiting    the last call failed and its backoff runs
//   resting    the backoff passed in a hidden page, which calls nothing until
//              it is shown
//   running    the call's result was posted
//   failed     a failure is shown and the iframe is gone
//   reloading  a 401 reloads the page
// reading and rereading go to mounted when the read is answered; mounted to
// calling on ui/notifications/initialized; calling to running once the tool's
// result is posted, and to waiting on a failed call; waiting, once its backoff
// has passed, to calling, or to resting while the page is hidden; resting to
// calling once the page is shown. A failure above in any of them goes to
// failed; a 401 goes to failed from rereading and to reloading from the
// others. Neither failed nor reloading takes any input. Each step after an
// await runs only while the phase is still one it may run in.
const PROTOCOL = "2026-01-26";
const VERSION = "1";
const NOT_FOUND = -32601;
const INTERNAL = -32603;
const RELAYED = new Set(["tools/call", "ui/update-model-context"]);
const REFUSED = new Set([NOT_FOUND, -32602, 400, 403]); // app.js's, whose 401 reloads this page
const FIRST_DELAY = 1000;
const LAST_DELAY = 30000;
const RELOADED = "mcp-app-tab-reloaded"; // the sessionStorage key a 401's reload sets
const CAPABILITIES = { serverTools: {}, updateModelContext: { text: {} } };
const CONTEXT = { displayMode: "fullscreen", availableDisplayModes: ["fullscreen"] };
const STYLE = `html, body { margin: 0; height: 100%; }
iframe { display: block; border: 0; width: 100%; height: 100%; }
#text.error { color: #b00020; white-space: pre-wrap; overflow-wrap: anywhere; }`;

const stated = document.body.dataset;
const shown = document.querySelector("#text");
let phase = sessionStorage.getItem(RELOADED) === null ? "reading" : "rereading";
sessionStorage.removeItem(RELOADED);
let frame = null; // the app page's iframe, from mounted until failed
let args = null; // the stated tool's arguments
let delay = FIRST_DELAY; // waiting's next
let lastId = 0;

// The relay answered 401.
class Lapsed extends Error {}

// An error with the JSON-RPC error's code or the relay's status.
const coded = (message, code) => Object.assign(new Error(message), { code });

const LIVE = new Set(["mounted", "calling", "waiting", "resting", "running"]);
const live = () => LIVE.has(phase);

function post(message) {
  frame.contentWindow.postMessage({ jsonrpc: "2.0", ...message }, "*");
}

function fail(e) {
  if (phase === "failed" || phase === "reloading") return;
  phase = "failed";
  console.error(e);
  frame = null;
  shown.textContent = e instanceof Error ? e.message : String(e);
  shown.className = "error";
  document.body.replaceChildren(shown);
}

function lapsed(e) {
  if (phase === "failed" || phase === "reloading") return;
  if (phase === "rereading") {
    fail(new Error(`${e.message} again after the page reloaded to sign in: open the page's link again`));
    return;
  }
  phase = "reloading";
  sessionStorage.setItem(RELOADED, "1");
  location.reload();
}

const stopped = (e) => e instanceof Lapsed ? lapsed(e) : fail(e);

// The relay's response to the request; a 401 throws Lapsed.
async function relay(request) {
  const { method } = request;
  let r, text;
  try {
    r = await fetch(stated.relay, { method: "POST", headers: { "Content-Type": "application/json" },
      body: JSON.stringify(request) });
    text = await r.text();
  } catch (e) {
    throw new Error(`${method}: the POST to the relay failed: ${e.message}`);
  }
  if (r.status === 401) throw new Lapsed(`${method}: the relay answered 401`);
  if (r.status !== 200) throw coded(`${method}: the relay answered ${r.status}: ${text.slice(0, 500)}`, r.status);
  let m;
  try { m = JSON.parse(text); } catch { m = null; }
  if (m === null || typeof m !== "object" || m.jsonrpc !== "2.0" || m.id !== request.id || ("result" in m) === ("error" in m))
    throw new Error(`${method}: the relay's answer is not the request's JSON-RPC response: ${text.slice(0, 500)}`);
  return m;
}

// The page's own request over the relay: its result.
async function call(method, params) {
  const m = await relay({ jsonrpc: "2.0", id: ++lastId, method, params });
  if ("error" in m) throw coded(`${method}: ${JSON.stringify(m.error)}`, m.error?.code);
  return m.result;
}

async function relayed({ id, method, params }) {
  try {
    const m = await relay({ jsonrpc: "2.0", id, method, params });
    if (!live()) return;
    post("error" in m ? { id, error: m.error } : { id, result: m.result });
  } catch (e) {
    if (e instanceof Lapsed) lapsed(e);
    else if (live()) post({ id, error: { code: INTERNAL, message: e.message } });
  }
}

function answer(m) {
  if (RELAYED.has(m.method)) relayed(m);
  else if (m.method === "ui/initialize")
    post({ id: m.id, result: { protocolVersion: PROTOCOL, hostInfo: { name: "mcp-app-tab", version: VERSION },
      hostCapabilities: CAPABILITIES, hostContext: CONTEXT } });
  else if (m.method === "ui/request-display-mode") post({ id: m.id, result: { mode: "fullscreen" } });
  else post({ id: m.id, error: { code: NOT_FOUND, message: "Method not found" } });
}

async function initialized() {
  if (phase !== "mounted") return;
  post({ method: "ui/notifications/tool-input", params: { arguments: args } });
  await calling();
}

async function calling() {
  phase = "calling";
  let result;
  try {
    result = await call("tools/call", { name: stated.tool, arguments: args });
  } catch (e) {
    if (phase !== "calling") return;
    if (e instanceof Lapsed || REFUSED.has(e.code)) stopped(e);
    else waiting(e);
    return;
  }
  if (phase !== "calling") return;
  post({ method: "ui/notifications/tool-result", params: result });
  phase = "running";
}

function waiting(e) {
  phase = "waiting";
  console.error(e);
  setTimeout(waited, delay);
  delay = Math.min(delay * 2, LAST_DELAY);
}

// waiting's backoff passed, unless a relayed request's 401 ended it.
function waited() {
  if (phase !== "waiting") return;
  if (document.visibilityState === "hidden") phase = "resting";
  else calling();
}

function seen() {
  if (phase === "resting" && document.visibilityState !== "hidden") calling();
}

function received({ source, data: m }) {
  if (!live() || source !== frame.contentWindow) return;
  if (m === null || typeof m !== "object" || m.jsonrpc !== "2.0" || typeof m.method !== "string") return;
  if ("id" in m) answer(m);
  else if (m.method === "ui/notifications/initialized") initialized();
}

// resources/read's result: the app page's text.
function page(r) {
  const c = r?.contents?.[0];
  if (typeof c?.text === "string") return c.text;
  if (typeof c?.blob === "string") return new TextDecoder().decode(Uint8Array.fromBase64(c.blob));
  throw new Error(`resources/read: ${stated.uri} answered no text`);
}

// reading goes to mounted.
function mount(html) {
  document.title = new DOMParser().parseFromString(html, "text/html").title;
  frame = document.createElement("iframe");
  frame.setAttribute("sandbox", "allow-scripts allow-forms");
  frame.srcdoc = html;
  phase = "mounted";
  document.body.replaceChildren(frame);
  frame.focus();
}

// The stated tool's arguments, a JSON object.
function argued() {
  let a = null;
  try { a = JSON.parse(stated.arguments ?? "null"); } catch {}
  if (a === null || typeof a !== "object" || Array.isArray(a))
    throw new Error(`the page's data-arguments is not a JSON object: ${stated.arguments}`);
  return a;
}

async function start() {
  document.head.append(Object.assign(document.createElement("style"), { textContent: STYLE }));
  window.addEventListener("message", received);
  document.addEventListener("visibilitychange", seen);
  try {
    args = argued();
    const r = await call("resources/read", { uri: stated.uri });
    if (phase !== "reading" && phase !== "rereading") return;
    mount(page(r));
  } catch (e) {
    stopped(e);
  }
}

start();
