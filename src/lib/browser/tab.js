// tab.js - an MCP Apps host (ext-apps, protocol "2026-01-26") in a browser
// tab, for a client that renders no MCP App. MCP-APP:TAB-PAGE+ lays it in a
// page, inline, after a body whose data attributes state the app page's
// ui:// URI (data-uri), the relay URL (data-relay), a tool's name
// (data-tool) and its arguments, a JSON object's text (data-arguments). The
// relay takes one JSON-RPC 2.0 request per POST, the request as the body,
// and answers 200 with its response, or 401 once the relay URL's sign-in is no
// longer held. A GET of the page's own address answers the page with a relay
// URL whose sign-in is held, or redirects a browser that must sign in first.
// The page speaks JSON-RPC 2.0 with the app page, mounted in an iframe, over
// postMessage, and takes messages only from that iframe's window:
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
//            relay and posts its result as ui/notifications/tool-result. Each
//            load of the page calls the tool, and again when the call failed,
//            so the tool must be one that may be called again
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
//   401      a relay answer 401 renews the relay URL: the page GETs its own
//            address, redirects not followed, and an answer 200 with a page of
//            the same data-uri and data-tool gives the data-relay that every
//            request goes to from then on. Requests answered 401 meanwhile
//            share that GET, and one whose URL was renewed since it was sent
//            needs none. Each is then made once more, as it was, within the
//            60 s it has in all: the app page gives up on it then, so a later
//            one would run after the view said that it failed. When nothing
//            answers the GET, or a status from 500 up does, each fails as a
//            POST answered so does and is never made again; the next request
//            answered 401 GETs the page again
//   lapsed   any other answer to that GET, a redirect to a sign-in among them,
//            or a 401 to the request made once more, reloads the page, whose
//            load signs in again, unless a reload loaded this page and its
//            first read has not ended yet: then it is a failure, so a sign-in
//            that keeps lapsing never reloads in a loop.
//            sessionStorage carries the reload's mark to the next load, which
//            reads and removes it.
//   failure  the iframe, if any, is removed and the failure shown in #text:
//            data-arguments is not a JSON object, or the page's own request, its
//            read or the stated tool's call, was refused
//
// The page's own request ends as app.js reads an ask: answered; refused, by a
// JSON-RPC error saying that the method, the tool or the resource does not
// exist (-32601, -32602, -32002), a relay answer 400 or 403, or a read's answer
// that holds no page; lapsed, as above; or failed, by anything else, which may
// pass. A tool error is an answer, which the view is posted. A failed request
// is made again after 1 s, doubling to 30 s and 1 s again from the first call,
// and by a hidden page once it is shown. Until it is answered #text says why,
// alone for a read and above the iframe for a call:
//   down     nothing answered: the POST, or the GET after its 401, failed or
//            had no answer in 60 s, or a gateway answered it (502, 503, 504).
//            That the service is not answering; for a call only after 60 s
//            without an answer, since otherwise the view asks the same server
//            and says so itself
//   else     the server is up and failed: its reason
//
// The page is a machine over phase, step(input, value) its one entry. The
// states are
//   reading       resources/read is with the relay
//   read-waiting  the last read failed and its backoff runs
//   read-resting  the backoff passed in a hidden page
//   mounted       the iframe runs and takes the keyboard's focus once the app
//                 page has loaded, and again whenever this page gets it in the
//                 iframe's place, so its keys work with no click first
//   calling       the stated tool's call is with the relay
//   call-waiting  the last call failed and its backoff runs
//   call-resting  the backoff passed in a hidden page
//   running       the call's result was posted
//   failed        a failure is shown and the iframe is gone
//   reloading     a lapsed request reloads the page
// and the inputs
//   answered, refused, failed  the page's own request's ends
//   lapsed        the page's own request or a relayed one lapsed
//   waited        the backoff passed
//   visible       the page was shown
//   initialized   the iframe's ui/notifications/initialized
//   request       the iframe's request
//   relayed       the message that answers a relayed request
// The table:
//   reading       answered: mounted
//                 refused: failed
//                 failed: read-waiting
//                 lapsed: reloading, or failed in a page a lapsed request
//                 reloaded, before any read there has failed
//   read-waiting  waited: read-resting when hidden, else reading
//   read-resting  visible: reading
//   mounted       initialized: calling, the tool's input posted
//   calling       answered: running, the result posted and #text gone
//                 refused: failed
//                 failed: call-waiting
//   call-waiting  waited: call-resting when hidden, else calling
//   call-resting  visible: calling
// While the iframe runs, from mounted to running, request is answered or
// relayed, relayed is posted to the iframe, and lapsed goes to reloading.
// Neither failed nor reloading takes any input. Every other pairing is one
// that cannot arrive or changes nothing, named none.
const PROTOCOL = "2026-01-26";
const VERSION = "1";
const NOT_FOUND = -32601;
const INTERNAL = -32603;
const RELAYED = new Set(["tools/call", "ui/update-model-context"]);
const REFUSED = new Set([NOT_FOUND, -32602, -32002, 400, 403]);
const GATEWAY = new Set([502, 503, 504]);
const FIRST_DELAY = 1000;
const LAST_DELAY = 30000;
const REQUEST_MS = 60000; // a request's deadline, app.js's, and the renewal's GET's
const RELOADED = "mcp-app-tab-reloaded"; // the sessionStorage key a lapsed request's reload sets
const CAPABILITIES = { serverTools: {}, updateModelContext: { text: {} } };
const CONTEXT = { displayMode: "fullscreen", availableDisplayModes: ["fullscreen"] };
const DOWN = "The service is not answering. This view opens by itself once it does.";
const FAILING = "This view could not be loaded. The page keeps trying by itself. The server's reason: ";
const STYLE = `html, body { margin: 0; height: 100%; }
body { display: flex; flex-direction: column; }
iframe { display: block; flex: 1; min-height: 0; border: 0; width: 100%; }
#text { flex: none; max-height: 30vh; overflow-y: auto; padding: 8px; font: 14px system-ui, sans-serif;
  white-space: pre-wrap; overflow-wrap: anywhere; }
#text.error { color: #b00020; }`;

const stated = document.body.dataset;
const shown = document.querySelector("#text");
let reloaded = sessionStorage.getItem(RELOADED) !== null; // a lapsed request reloaded this page, and no read has failed since
sessionStorage.removeItem(RELOADED);
let phase = "reading";
let frame = null; // the app page's iframe, once mounted
let args = null; // the stated tool's arguments
let delay = FIRST_DELAY; // the next backoff
let lastId = 0;
let renewal = null; // the GET of the page under way, which each request answered 401 meanwhile waits for

// The relay answered 401, and no new relay URL or a second 401 followed.
class Lapsed extends Error {}

// Nothing answered the relay's POST or the page's GET.
class Down extends Error {}

// The request had no answer in REQUEST_MS.
class Late extends Down {}

// An error with the JSON-RPC error's code or the relay's status.
const coded = (message, code) => Object.assign(new Error(message), { code });

const hidden = () => document.visibilityState === "hidden";

function post(message) {
  frame.contentWindow.postMessage({ jsonrpc: "2.0", ...message }, "*");
}

// The relay's response to one POST of the request, which signal ends.
async function posted(request, signal) {
  const { method } = request;
  let r, text;
  try {
    r = await fetch(stated.relay, { method: "POST", headers: { "Content-Type": "application/json" },
      body: JSON.stringify(request), signal });
    text = await r.text();
  } catch (e) {
    if (signal.aborted) throw new Late(`${method}: no response in ${REQUEST_MS / 1000} s`);
    throw new Down(`${method}: the POST to the relay failed: ${e.message}`);
  }
  if (r.status === 401) throw new Lapsed(`${method}: the relay answered 401`);
  if (r.status !== 200) {
    const message = `${method}: the relay answered ${r.status}: ${text.slice(0, 500)}`;
    throw GATEWAY.has(r.status) ? new Down(message) : coded(message, r.status);
  }
  let m;
  try { m = JSON.parse(text); } catch { m = null; }
  if (m === null || typeof m !== "object" || m.jsonrpc !== "2.0" || m.id !== request.id || ("result" in m) === ("error" in m))
    throw new Error(`${method}: the relay's answer is not the request's JSON-RPC response: ${text.slice(0, 500)}`);
  return m;
}

// The relay's response to the request, which has REQUEST_MS in all, made once
// more when a 401 answers it, on the relay URL a renewal gives.
async function relay(request) {
  const signal = AbortSignal.timeout(REQUEST_MS);
  const url = stated.relay;
  try { return await posted(request, signal); } catch (e) { if (!(e instanceof Lapsed)) throw e; }
  if (stated.relay === url) await (renewal ??= renewed().finally(() => { renewal = null; }));
  return posted(request, signal);
}

// The page's own request over the relay, whose result read takes.
async function own(method, params, read) {
  let value;
  try {
    const m = await relay({ jsonrpc: "2.0", id: ++lastId, method, params });
    if ("error" in m) throw coded(String(m.error?.message), m.error?.code);
    value = read(m.result);
  } catch (e) {
    step(e instanceof Lapsed ? "lapsed" : REFUSED.has(e.code) ? "refused" : "failed", e);
    return;
  }
  step("answered", value);
}

// resources/read's result: the app page's text.
function page(r) {
  const c = r?.contents?.[0];
  if (typeof c?.text === "string") return c.text;
  if (typeof c?.blob === "string") return new TextDecoder().decode(Uint8Array.fromBase64(c.blob));
  throw coded(`resources/read: ${stated.uri} answered no text`, NOT_FOUND);
}

function reading() {
  phase = "reading";
  own("resources/read", { uri: stated.uri }, page);
}

function mount(html) {
  phase = "mounted";
  delay = FIRST_DELAY;
  document.title = new DOMParser().parseFromString(html, "text/html").title;
  frame = document.createElement("iframe");
  frame.setAttribute("sandbox", "allow-scripts allow-forms");
  frame.srcdoc = html;
  // Chrome runs the sandboxed srcdoc in a process of its own. That process,
  // when it learns that the page has the focus before it learns which frame has
  // it, takes it to be the main frame and tells the browser so: the keys then
  // go to this page, though the iframe stays its active element. So the iframe
  // is focused at its load, once the process is there to be told, and again
  // when this window's focus event shows that the process's word came last; in
  // the next frame, since Chrome drops a frame's focus made during the event.
  frame.onload = () => frame.focus();
  window.addEventListener("focus", () => requestAnimationFrame(refocused));
  document.body.replaceChildren(frame);
}

function refocused() {
  if (document.activeElement !== frame) return;
  frame.blur(); // focus() does nothing to an active element
  frame.focus();
}

function initialized() {
  post({ method: "ui/notifications/tool-input", params: { arguments: args } });
  calling();
}

function calling() {
  phase = "calling";
  own("tools/call", { name: stated.tool, arguments: args }, (r) => r);
}

function running(result) {
  phase = "running";
  shown.remove();
  post({ method: "ui/notifications/tool-result", params: result });
}

function say(text, name) {
  shown.textContent = text;
  shown.className = name;
}

function waiting(state, e) {
  phase = state;
  console.error(e);
  if (e instanceof Down) say(DOWN, "");
  else say(`${FAILING}${e.message}`, "error");
  setTimeout(() => step("waited"), delay);
  delay = Math.min(delay * 2, LAST_DELAY);
}

// #text goes above the iframe, which would load again if it were moved.
function callWaiting(e) {
  waiting("call-waiting", e);
  if (e instanceof Down && !(e instanceof Late)) shown.remove();
  else frame.before(shown);
}

function fail(e) {
  phase = "failed";
  console.error(e);
  say(e.message, "error");
  document.body.replaceChildren(shown);
}

function reload() {
  phase = "reloading";
  sessionStorage.setItem(RELOADED, "1");
  location.reload();
}

function relapsed(e) {
  if (reloaded) fail(new Error(`${e.message} again after the page reloaded to sign in: open the page's link again`));
  else reload();
}

async function relayed({ id, method, params }) {
  try {
    const m = await relay({ jsonrpc: "2.0", id, method, params });
    step("relayed", "error" in m ? { id, error: m.error } : { id, result: m.result });
  } catch (e) {
    if (e instanceof Lapsed) step("lapsed", e);
    else step("relayed", { id, error: { code: INTERNAL, message: e.message } });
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

const none = () => {};
const NONE = { answered: none, refused: none, failed: none, lapsed: none, waited: none, visible: none,
  initialized: none, request: none, relayed: none };
const LIVE = { ...NONE, lapsed: reload, request: answer, relayed: post }; // the iframe runs
// phase -> input -> transition(value); every input in every phase.
const table = {
  reading: { ...NONE, answered: mount, refused: fail, failed: (e) => { reloaded = false; waiting("read-waiting", e); }, lapsed: relapsed },
  "read-waiting": { ...NONE, waited: () => { if (hidden()) phase = "read-resting"; else reading(); } },
  "read-resting": { ...NONE, visible: reading },
  mounted: { ...LIVE, initialized },
  calling: { ...LIVE, answered: running, refused: fail, failed: callWaiting },
  "call-waiting": { ...LIVE, waited: () => { if (hidden()) phase = "call-resting"; else calling(); } },
  "call-resting": { ...LIVE, visible: calling },
  running: LIVE,
  failed: NONE,
  reloading: NONE,
};
function step(input, value) {
  table[phase][input](value);
}

// Takes the relay URL of the page its own address answers now. Down when
// nothing answers, Lapsed when anything but this page does.
async function renewed() {
  let r, text;
  try {
    r = await fetch(location.href, { redirect: "manual", cache: "no-store", signal: AbortSignal.timeout(REQUEST_MS) });
    text = await r.text();
  } catch (e) {
    throw new Down(`the page's address: the GET failed: ${e.message}`);
  }
  if (r.status >= 500) {
    const message = `the page's address was answered ${r.status}: ${text.slice(0, 500)}`;
    throw GATEWAY.has(r.status) ? new Down(message) : new Error(message);
  }
  const next = r.status === 200 ? new DOMParser().parseFromString(text, "text/html").body.dataset : {};
  if (!next.relay || next.uri !== stated.uri || next.tool !== stated.tool)
    throw new Lapsed("the relay answered 401 and the page's address gave no new relay URL");
  stated.relay = next.relay;
}

function received({ source, data: m }) {
  if (frame === null || source !== frame.contentWindow) return;
  if (m === null || typeof m !== "object" || m.jsonrpc !== "2.0" || typeof m.method !== "string") return;
  if ("id" in m) step("request", m);
  else if (m.method === "ui/notifications/initialized") step("initialized");
}

// The stated tool's arguments, a JSON object.
function argued() {
  let a = null;
  try { a = JSON.parse(stated.arguments ?? "null"); } catch {}
  if (a === null || typeof a !== "object" || Array.isArray(a))
    throw new Error(`the page's data-arguments is not a JSON object: ${stated.arguments}`);
  return a;
}

function start() {
  document.head.append(Object.assign(document.createElement("style"), { textContent: STYLE }));
  try { args = argued(); } catch (e) { fail(e); return; }
  window.addEventListener("message", received);
  document.addEventListener("visibilitychange", () => { if (!hidden()) step("visible"); });
  reading();
}

start();
