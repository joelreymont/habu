// page.js - a host page's view of a mounted module, shared by host.js
// (index.html) and view.js (view.html): both pages hold a canvas and a
// #toolbar under a #viewport, a #tree whose parent #side scrolls it, a #text
// and a form's input, and no file picker; view.html also holds #keys, buttons under #viewport whose data-key
// names a zoom of a shown image, and #edge, the tree's right edge (treeEdge). This file shows the module's text, tree,
// toolbar, labels and SVG images and whether its view is at rest, zooms and
// pans a shown image, enables its field, and sends the view the field's text,
// each toolbar press, value and shortcut, and each file dropped on the page. It imports nothing, so view.js
// can import it from a blob: URL.
//
// SVG is shown through an img element, whose processing mode disables scripts,
// interaction and external references; supplied markup is never inserted into
// the document: a toolbar icon is a path element made here whose d the host
// checked as path data (turn.js record 18).

export const canvas = document.querySelector("canvas");
const field = document.querySelector("form input");
const shown = document.querySelector("#text");
const tree = document.querySelector("#tree");
const frame = document.querySelector("#viewport");
const bar = document.querySelector("#toolbar");
const zooms = document.querySelector("#keys");
const keys = frame.querySelectorAll("#keys button[data-key]");

export function show(s, error) {
  shown.textContent = s;
  shown.className = error ? "error" : "";
}

export function fail(e) {
  show(String(e), true);
  console.error(e);
}

export function enable(enabled) {
  field.disabled = !enabled;
}

// Whether the view is busy or at rest, as #viewport's aria-busy, which a
// page that drives the view waits on before it reads the view: busy while
// viewport.js's rest machine is (onBusy) and while the latest tree's
// scrolled ask is due and not yet posted (sceneTree), after which the rest
// machine holds the view busy until a settled of 1 the module states after
// the ask (viewport.js scrolled). So once the run that drew the tree ends,
// no settled the module stated before it saw the ask leaves the view at
// rest. At each rest the machine states, the shown mark of what the view
// shows (turn.js record 22) is #viewport's data-shown, and while it shows a
// fault in that mark's place #viewport's data-fault is "true", removed at a
// rest that shows none; both are set before aria-busy goes false and kept
// while busy. aria-busy is absent until the machine's first call, and
// data-shown until its first rest.
let machine; // the rest machine's last state, true busy, false at rest; undefined before its first call
let due = false; // whether the latest tree's scrolled ask is due and not yet posted
const markBusy = () => {
  if (machine !== undefined) frame.setAttribute("aria-busy", String(machine || due));
};

export function busy(state, mark, fault) {
  if (!state) {
    frame.setAttribute("data-shown", String(mark));
    if (fault) frame.setAttribute("data-fault", "true");
    else frame.removeAttribute("data-fault");
  }
  machine = state;
  markBusy();
}

// How far a scroller's start edge moves so that a..b lies within its visible
// lo..hi, keeping a in view when a..b is the longer: 0 when it lies within.
const nearest = (a, b, lo, hi) => (a < lo ? a - lo : b > hi ? Math.min(b - hi, a - lo) : 0);

// The tree (turn.js record 5) as a scrolling list of one-line entries, lines
// made only for the record's slice. #tree's parent, #side, scrolls it; #tree
// is a block count lines tall that holds the slice's lines first lines down.
// The line height is measured from one rendered entry: every entry is one
// line of one fixed height (index.html, view.html), and no style or box of any
// other entry is read. The page keeps no state of the tree's: an entry's toggle shows its
// open, and a press calls onControl(key, "close") when it is true, else
// onControl(key, "open"); a label shows its pressed, and a press calls
// onControl(key, "select"); the module answers with a new tree. reveal, when
// not -1, scrolls #side the least that brings entry reveal's line into view,
// never the page. After each tree, scroll of #side and resize of it, when the
// lines #side shows are not all among the tree's, the page calls
// onScrolled(first, count) once for those lines and #side's height of lines
// before and after them, within the tree, unless that is the range it last
// asked for; a tree's call comes from a microtask, never inside the tree's
// callback (turn.js run), and the view is held busy from the tree until that
// call is made (busy). When focus was on an entry's toggle or label, the
// same control of the entry with the same key has it after a tree that has
// that control. An entry whose dim is true has class dim on its line and is
// otherwise as any entry. signal, when given, ends the scroll listener and the
// resize observer on #side once it aborts, so a disposed view leaves neither
// on a #side its restart detached.
export function sceneTree(onControl, onScrolled, signal) {
  const side = tree.parentElement;
  let held = { count: 0, first: 0, entries: [] };
  let line = 0; // the line height in CSS px, 0 until an entry is laid out
  let asked = ""; // the range last asked for, "first,count"
  let trees = 0; // the trees drawn; only the latest's microtask ends due
  let buttons = new Map(); // an entry key -> its label button
  let toggles = new Map(); // an entry key -> its toggle

  // #tree's top in #side's scrolled content.
  const offset = () =>
    tree.getBoundingClientRect().top - side.getBoundingClientRect().top - side.clientTop + side.scrollTop;

  // The range to ask for, [first, count], or undefined when the tree holds
  // every line #side shows or the range is the one last asked for. A tree
  // drawn while #side had no layout, as in a hidden tab, measured 0; the
  // first scroll or resize after it has a size measures the line here.
  const wanted = () => {
    line ||= tree.querySelector("li")?.offsetHeight || 0;
    if (!line) return;
    const { count, first, entries } = held;
    const top = side.scrollTop - offset(), height = side.clientHeight;
    const lo = Math.max(0, Math.floor(top / line));
    const hi = Math.min(count, Math.ceil((top + height) / line));
    if (lo >= hi || (lo >= first && hi <= first + entries.length)) return;
    const margin = Math.ceil(height / line);
    const from = Math.max(0, lo - margin), to = Math.min(count, hi + margin);
    if (asked !== `${from},${to - from}`) return [from, to - from];
  };
  const ask = () => {
    const range = wanted();
    if (range === undefined) return;
    asked = range.join();
    onScrolled(...range);
  };
  side.addEventListener("scroll", ask, { signal });
  const observer = new ResizeObserver(ask);
  observer.observe(side);
  signal?.addEventListener("abort", () => observer.disconnect());

  // The key of the entry whose control in controls has focus, or undefined.
  const focused = (controls) => {
    for (const [key, button] of controls)
      if (button === document.activeElement) return key;
  };

  return (next, reveal) => {
    const label = focused(buttons);
    const opener = focused(toggles);
    const list = document.createElement("ul");
    buttons = new Map();
    toggles = new Map();
    for (const entry of next.entries) {
      const item = document.createElement("li");
      item.className = entry.dim ? "tree-entry dim" : "tree-entry";
      item.style.setProperty("--depth", entry.depth);
      if (entry.open === undefined) {
        const spacer = document.createElement("span");
        spacer.className = "tree-spacer";
        item.append(spacer);
      } else {
        const toggle = document.createElement("button");
        toggle.type = "button";
        toggle.textContent = entry.open ? "▾" : "▸";
        toggle.setAttribute("aria-label", `${entry.open ? "Collapse" : "Expand"} ${entry.label}`);
        toggle.setAttribute("aria-expanded", String(entry.open));
        toggle.addEventListener("click", () => onControl(entry.key, entry.open ? "close" : "open"));
        item.append(toggle);
        toggles.set(entry.key, toggle);
      }
      const button = document.createElement("button");
      button.type = "button";
      button.className = "tree-label";
      button.textContent = entry.label;
      button.title = entry.label;
      button.setAttribute("aria-pressed", String(entry.pressed === true));
      button.addEventListener("click", () => onControl(entry.key, "select"));
      item.append(button);
      buttons.set(entry.key, button);
      list.append(item);
    }
    tree.replaceChildren(list);
    held = next;
    line = list.firstElementChild?.offsetHeight || line;
    tree.style.height = `${next.count * line}px`;
    list.style.paddingTop = `${next.first * line}px`;
    (label === undefined ? toggles.get(opener) : buttons.get(label))?.focus({ preventScroll: true });
    if (reveal >= 0 && line) {
      const at = offset() + reveal * line;
      side.scrollTop += nearest(at, at + line, side.scrollTop, side.scrollTop + side.clientHeight);
    }
    due = wanted() !== undefined;
    markBusy();
    const drawn = ++trees;
    queueMicrotask(() => {
      try {
        ask();
      } finally {
        if (drawn === trees) due = false;
        markBusy();
      }
    });
  };
}

// The tree's width, --tree-width on the document's root, which outlives a
// restart's new body, and which view.html holds within its bounds; WIDTH_KEY is
// its key in localStorage. EDGE_STEPS is how far a key moves the edge, in px.
const WIDTH = "--tree-width";
const WIDTH_KEY = "tree-width";
const EDGE_STEPS = { ArrowLeft: -16, ArrowRight: 16 };

// #edge, the tree's right edge: a drag moves it with the pointer, the left and
// right arrow keys by EDGE_STEPS while it has focus, and a double click to the
// least width that cuts no label of the lines #side shows. The width a person
// leaves it at holds for the page's later views and, through localStorage,
// after a reload; a frame denied storage keeps it for the page's life. A frame
// too narrow for the width shows less and keeps the width for when it grows.
// aria-valuenow is the tree's share of the frame in percent, aria-valuetext its
// width. signal ends a drag, removes the listeners and stops the observer once
// it aborts.
export function treeEdge(signal) {
  const side = tree.parentElement;
  const edge = document.querySelector("#edge");
  const root = document.documentElement;
  let held = null; // the dragging pointer's id and x at its press, with the widths then (now), or null

  const widen = (px) => root.style.setProperty(WIDTH, `${px}px`);
  // The width shown and the one chosen, which a narrow frame shows less of.
  const now = () => ({ shown: side.offsetWidth, chosen: root.style.getPropertyValue(WIDTH) });
  // Ends a move of the edge from start: the width shown is the one chosen, not
  // one past the bounds the move asked for; a move that ends where it started,
  // or while the edge is not shown (a hidden frame, or one under 720 px),
  // leaves the one chosen before.
  const keep = (start) => {
    if (!edge.offsetWidth || side.offsetWidth === start.shown) {
      root.style.setProperty(WIDTH, start.chosen);
      return;
    }
    widen(side.offsetWidth);
    try { localStorage.setItem(WIDTH_KEY, String(side.offsetWidth)); } catch { /* denied: the root keeps it */ }
  };
  const fit = () => {
    const box = side.getBoundingClientRect();
    const seen = [...tree.querySelectorAll(".tree-label")].filter((label) => {
      const r = label.getBoundingClientRect();
      return r.bottom > box.top && r.top < box.bottom;
    });
    if (!seen.length) return;
    const start = now();
    // The width the widest line needs at the present one. An indent is capped
    // at a share of the width (view.html), so a narrower tree may need less
    // still: from the greatest width down until it needs all it has.
    const need = () => Math.ceil(Math.max(...seen.map((label) => label.getBoundingClientRect().right)) -
      box.left + side.offsetWidth - side.clientWidth);
    tree.classList.add("fitting");
    widen(innerWidth);
    for (let has = side.offsetWidth, next; (next = need()) < has; has = next) widen(next);
    tree.classList.remove("fitting");
    keep(start);
  };

  if (root.style.getPropertyValue(WIDTH) === "") {
    let stored = 0;
    try { stored = parseInt(localStorage.getItem(WIDTH_KEY)); } catch { /* denied */ }
    if (stored > 0) widen(stored);
  }
  // Tells the width at each change of the tree's or the frame's, and as a
  // hidden frame shows.
  const sized = new ResizeObserver(() => {
    edge.setAttribute("aria-valuenow", String(Math.round(100 * side.offsetWidth / innerWidth)));
    edge.setAttribute("aria-valuetext", `${side.offsetWidth} px`);
  });
  sized.observe(side);
  sized.observe(document.body);
  const drop = () => {
    if (held) keep(held);
    held = null;
  };
  signal.addEventListener("abort", () => {
    drop();
    sized.disconnect();
  });
  edge.addEventListener("pointerdown", (e) => {
    if (e.button !== 0 || held) return;
    edge.setPointerCapture(e.pointerId);
    held = { id: e.pointerId, x: e.clientX, ...now() };
  }, { signal });
  edge.addEventListener("pointermove", (e) => {
    if (held?.id === e.pointerId) widen(held.shown + e.clientX - held.x);
  }, { signal });
  // Capture ends with the pointer's release or cancellation.
  edge.addEventListener("lostpointercapture", (e) => {
    if (held?.id === e.pointerId) drop();
  }, { signal });
  edge.addEventListener("dblclick", fit, { signal });
  edge.addEventListener("keydown", (e) => {
    const step = EDGE_STEPS[e.key];
    if (step === undefined || e.ctrlKey || e.altKey || e.metaKey) return;
    e.preventDefault();
    const start = now();
    widen(start.shown + step);
    keep(start);
  }, { signal });
}

const SVG_NS = "http://www.w3.org/2000/svg";
// The help button's icon: a question mark in a circle.
const HELP_ICON = "M12 22a10 10 0 1 0 0-20a10 10 0 1 0 0 20M9.1 9a3 3 0 0 1 5.8 1c0 2-3 3-3 3M12 17h.01";

// An icon of path data d at 16 CSS px in a 24 x 24 box, stroked in
// currentColor at width 2 with round caps and joins and no fill.
const icon = (d) => {
  const svg = document.createElementNS(SVG_NS, "svg");
  for (const [name, value] of [["viewBox", "0 0 24 24"], ["width", "16"], ["height", "16"],
    ["fill", "none"], ["stroke", "currentColor"], ["stroke-width", "2"],
    ["stroke-linecap", "round"], ["stroke-linejoin", "round"], ["aria-hidden", "true"]])
    svg.setAttribute(name, value);
  const path = document.createElementNS(SVG_NS, "path");
  path.setAttribute("d", d);
  svg.append(path);
  return svg;
};

// An entry's face: its icon, else its label as text.
const face = (entry) => (entry.icon === undefined ? document.createTextNode(entry.label) : icon(entry.icon));

// "label (shortcut)", or the label when the entry has no shortcut.
const tip = (entry) => (entry.shortcut === undefined ? entry.label : `${entry.label} (${entry.shortcut})`);

// pressed as aria-pressed, which an entry that does not state it lacks.
const markPressed = (el, entry) => {
  if (typeof entry.pressed === "boolean") el.setAttribute("aria-pressed", String(entry.pressed));
  else el.removeAttribute("aria-pressed");
};

// Whether el takes typed text, so that a key pressed in it is the text's.
const UNTYPED = new Set(["button", "checkbox", "color", "file", "image", "radio", "range", "reset", "submit"]);
const typing = (el) => el instanceof Element && (el.localName === "textarea" || el.isContentEditable ||
  (el.localName === "input" && !UNTYPED.has(el.type)));

// The page's toolbar state, which listen's key handling reads: the entries last
// stated, the renderer's onEvent, and the open help screen, or null.
let stated = [];
let press = null;
let help = null;

const shortcuts = () => stated.filter((entry) => entry.shortcut !== undefined);

// The help screen, a modal dialog; closing it, by Escape, ? or its button,
// removes it and returns focus to the element that had it.
const openHelp = () => {
  if (help) return;
  const before = document.activeElement;
  help = document.createElement("dialog");
  help.className = "help";
  help.setAttribute("aria-label", "Keyboard shortcuts");
  // The help screen's content: every entry with a shortcut by group, in the
  // toolbar's order, each with its icon, label and key.
  const groups = new Map();
  for (const entry of shortcuts()) {
    const name = entry.group ?? "";
    if (!groups.has(name)) groups.set(name, []);
    groups.get(name).push(entry);
  }
  const title = document.createElement("h2");
  title.textContent = "Keyboard shortcuts";
  const parts = [title];
  for (const [name, entries] of groups) {
    const section = document.createElement("section");
    if (name !== "") {
      const heading = document.createElement("h3");
      heading.textContent = name;
      section.append(heading);
    }
    const list = document.createElement("dl");
    for (const entry of entries) {
      const term = document.createElement("dt");
      const key = document.createElement("kbd");
      key.textContent = entry.shortcut;
      term.append(key);
      const what = document.createElement("dd");
      if (entry.icon !== undefined) what.append(icon(entry.icon));
      what.append(entry.label);
      list.append(term, what);
    }
    section.append(list);
    parts.push(section);
  }
  const close = document.createElement("button");
  close.type = "button";
  close.textContent = "Close";
  close.addEventListener("click", () => help.close());
  parts.push(close);
  help.replaceChildren(...parts);
  help.addEventListener("close", () => {
    help.remove();
    help = null;
    before?.focus?.({ preventScroll: true });
  });
  document.body.append(help);
  help.showModal();
};

// A key pressed anywhere in the page, seen before its target sees it. A key
// the focused control uses is that control's alone: any key in a field that
// takes typed text (typing), so typing in a text entry's field never fires a
// shortcut, and a range's moving keys (RANGE_KEYS) in a range and the tree's
// edge's (EDGE_STEPS) on that edge, whose other keys still reach the shortcuts. While the help screen is open, ? and
// Escape close it and reach nothing else. Elsewhere, ? opens it while an entry
// has a shortcut, and away from the canvas, which sends its own keys to the
// module, a key with no Control, Alt or Meta held that is an entry's shortcut
// presses that entry.
const RANGE_KEYS = new Set(["ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown", "Home", "End", "PageUp", "PageDown"]);
const keyed = (e) => {
  if (e.isComposing) return;
  if (e.target instanceof HTMLInputElement && e.target.type === "range" && RANGE_KEYS.has(e.key)) return;
  if (e.target.id === "edge" && e.key in EDGE_STEPS) return;
  if (help) {
    if (e.key === "?" || e.key === "Escape") {
      e.preventDefault();
      e.stopPropagation();
      help.close();
    }
    return;
  }
  if (typing(e.target)) return;
  if (e.key === "?" && shortcuts().length) {
    e.preventDefault();
    e.stopPropagation();
    openHelp();
    return;
  }
  if (e.target === canvas || e.ctrlKey || e.altKey || e.metaKey) return;
  const entry = stated.find((entry) => entry.shortcut === e.key);
  if (!entry) return;
  e.preventDefault();
  press?.({ kind: "key", key: entry.key });
};

// The renderer of the toolbar record's entries (turn.js record 18) into
// #toolbar, to which [] leaves nothing. Consecutive entries of one group form a
// cluster, a role="group" named by the group, which the stylesheet draws as
// its own rounded pill. A button or item shows its icon, else its label, with
// the tooltip "label (shortcut)" or "label", the label as its accessible name,
// its shortcut as aria-keyshortcuts and a stated pressed as aria-pressed; a
// press calls onEvent({ kind: "key", key }). Consecutive items are one menu
// button, a popover placed below the button's right edge as it opens, whose
// face is its pressed item's, else its first item's, and whose tooltip and
// name are the group; the menu lists each item's icon, label and shortcut. A
// range is an input type=range, beside its icon or else its label, calling
// onEvent({ kind: "set", key, text }) with its value on each input; a text
// entry an input type=search, its icon leading inside the field when it has
// one and its label the placeholder and accessible name, calling it on
// change. While any entry has a shortcut the toolbar ends with the page's
// own help button, which opens the help screen. Entries that differ from the
// last ones in more than pressed and value rebuild the toolbar, the control
// of the entry with the focused one's key taking focus; others update it in
// place, so a dragged range and a focused button stay as they are, and a
// range's or text's value is set only when it differs from the value last
// stated. The page never flips pressed or keeps a value of its own: the
// module states each.
export function toolbar(onEvent) {
  press = onEvent;
  let snapshot = null;
  let controls = new Map(); // an entry key -> its control: a button, an item's button or an input
  let menus = new Map(); // an item's key -> its menu's button and face function
  let values = new Map(); // a range's or text's key -> the value last stated
  let helpButton = null;

  const button = (entry, cls) => {
    const el = document.createElement("button");
    el.type = "button";
    el.className = cls;
    el.title = tip(entry);
    el.setAttribute("aria-label", entry.label);
    if (entry.shortcut !== undefined) el.setAttribute("aria-keyshortcuts", entry.shortcut);
    markPressed(el, entry);
    return el;
  };

  const tool = (entry) => {
    const el = button(entry, "tool");
    el.append(face(entry));
    el.addEventListener("click", () => onEvent({ kind: "key", key: entry.key }));
    return el;
  };

  // The menu button of consecutive items and its face function.
  const menu = (items) => {
    const group = items[0].group;
    const opener = document.createElement("button");
    opener.type = "button";
    opener.className = "tool";
    opener.title = group;
    opener.setAttribute("aria-label", group);
    opener.setAttribute("aria-expanded", "false");
    const list = document.createElement("div");
    list.className = "menu";
    list.popover = "auto";
    list.setAttribute("aria-label", group);
    opener.popoverTargetElement = list;
    list.addEventListener("beforetoggle", (e) => {
      if (e.newState !== "open") return;
      const r = opener.getBoundingClientRect();
      list.style.top = `${r.bottom + 4}px`;
      list.style.right = `${document.documentElement.clientWidth - r.right}px`;
    });
    list.addEventListener("toggle", (e) => opener.setAttribute("aria-expanded", String(e.newState === "open")));
    for (const entry of items) {
      const el = button(entry, "menu-item");
      const mark = document.createElement("span");
      mark.className = "menu-icon";
      if (entry.icon !== undefined) mark.append(icon(entry.icon));
      const label = document.createElement("span");
      label.className = "menu-label";
      label.textContent = entry.label;
      el.append(mark, label);
      if (entry.shortcut !== undefined) {
        const key = document.createElement("kbd");
        key.textContent = entry.shortcut;
        el.append(key);
      }
      el.addEventListener("click", () => {
        list.hidePopover();
        onEvent({ kind: "key", key: entry.key });
      });
      controls.set(entry.key, el);
    }
    list.append(...items.map((entry) => controls.get(entry.key)));
    // The face of the pressed item, else the first item's; the group's name
    // when that item has no icon.
    const show = (entries) => {
      const top = entries.find((entry) => entry.pressed === true) ?? entries[0];
      opener.replaceChildren(top.icon === undefined ? document.createTextNode(group) : icon(top.icon));
    };
    show(items);
    // One owner for every item, so an update shows the menu's face once.
    const owner = { opener, show, keys: items.map((entry) => entry.key) };
    for (const entry of items) menus.set(entry.key, owner);
    return [opener, list];
  };

  const input = (entry) => {
    const wrap = document.createElement("label");
    wrap.title = entry.label;
    const el = document.createElement("input");
    el.setAttribute("aria-label", entry.label);
    if (entry.kind === "range") {
      wrap.className = "tool-input";
      wrap.append(face(entry));
      el.type = "range";
      el.min = String(entry.min);
      el.max = String(entry.max);
      el.value = String(entry.value);
      el.addEventListener("input", () => onEvent({ kind: "set", key: entry.key, text: el.value }));
    } else {
      wrap.className = "tool-search";
      if (entry.icon !== undefined) wrap.append(icon(entry.icon));
      el.type = "search";
      el.placeholder = entry.label;
      el.value = entry.value ?? "";
      el.addEventListener("change", () => onEvent({ kind: "set", key: entry.key, text: el.value }));
    }
    values.set(entry.key, entry.value);
    controls.set(entry.key, el);
    wrap.append(el);
    return wrap;
  };

  const build = (entries) => {
    const at = document.activeElement;
    let focused;
    for (const [key, el] of controls) if (el === at) focused = key;
    for (const [key, { opener }] of menus) if (opener === at) focused = key;
    const onHelp = helpButton !== null && helpButton === at;
    controls = new Map();
    menus = new Map();
    values = new Map();
    helpButton = null;
    const clusters = [];
    for (let i = 0; i < entries.length;) {
      const group = entries[i].group;
      const cluster = document.createElement("div");
      cluster.className = "cluster";
      if (group !== undefined) {
        cluster.setAttribute("role", "group");
        cluster.setAttribute("aria-label", group);
      }
      for (; i < entries.length && entries[i].group === group;) {
        const entry = entries[i];
        if (entry.kind === "item") {
          const items = [];
          for (; i < entries.length && entries[i].group === group && entries[i].kind === "item"; i++) items.push(entries[i]);
          cluster.append(...menu(items));
          continue;
        }
        if (entry.kind === "range" || entry.kind === "text") cluster.append(input(entry));
        else {
          const el = tool(entry);
          controls.set(entry.key, el);
          cluster.append(el);
        }
        i++;
      }
      clusters.push(cluster);
    }
    if (entries.some((entry) => entry.shortcut !== undefined)) {
      const cluster = document.createElement("div");
      cluster.className = "cluster";
      helpButton = button({ label: "Keyboard shortcuts", shortcut: "?" }, "tool");
      helpButton.append(icon(HELP_ICON));
      helpButton.addEventListener("click", openHelp);
      cluster.append(helpButton);
      clusters.push(cluster);
    }
    bar.replaceChildren(...clusters);
    // An item's focus goes to its menu's button, as the rebuilt menu is closed.
    (onHelp ? helpButton : menus.get(focused)?.opener ?? controls.get(focused))?.focus();
  };

  // pressed and value stated again, each control kept.
  const update = (entries) => {
    const byKey = new Map(entries.map((entry) => [entry.key, entry]));
    const shownMenus = new Set();
    for (const entry of entries) {
      const el = controls.get(entry.key);
      if (entry.kind === "range" || entry.kind === "text") {
        if (entry.value !== values.get(entry.key)) {
          el.value = entry.kind === "range" ? String(entry.value) : entry.value ?? "";
          values.set(entry.key, entry.value);
        }
        continue;
      }
      markPressed(el, entry);
      const owner = menus.get(entry.key);
      if (owner && !shownMenus.has(owner)) {
        shownMenus.add(owner);
        owner.show(owner.keys.map((key) => byKey.get(key)));
      }
    }
  };

  return (entries) => {
    stated = entries;
    const next = JSON.stringify(entries.map(({ pressed, value, ...rest }) => rest));
    if (next !== snapshot) {
      build(entries);
      snapshot = next;
    } else update(entries);
  };
}

let marks = []; // the shown labels' elements

// Each placed label (viewport.js onLabels), {text, x, y} in CSS pixels from
// the canvas's top-left, as a div.label over the canvas whose bottom centre
// is at that point, as the page's .label rule places it; the labels shown
// before are removed, and [] removes them all. A label holds its text as
// textContent and takes no pointer.
export function labels(placed) {
  for (const mark of marks) mark.remove();
  marks = placed.map(({ text, x, y }) => {
    const mark = document.createElement("div");
    mark.className = "label";
    mark.textContent = text;
    mark.style.left = `${canvas.offsetLeft + x}px`;
    mark.style.top = `${canvas.offsetTop + y}px`;
    return mark;
  });
  // Right after the canvas, before #toolbar and #keys, which then lie over them.
  canvas.after(...marks);
}

let image = null;
// The shown image's view: the frame's point p shows the image's fitted point
// (p - [dx, dy]) / scale, scale lying in 1..32.
let scale = 1, dx = 0, dy = 0;
let drag = null; // the panning pointer's id and last client point, or null

const place = () => {
  image.style.transform = `translate(${dx}px, ${dy}px) scale(${scale})`;
};

// The image scaled by k about the frame's point (x, y), its scale held in
// 1..32, so that point stays where it is.
const zoom = (k, x, y) => {
  const next = Math.min(32, Math.max(1, scale * k));
  dx = x - (x - dx) * next / scale;
  dy = y - (y - dy) * next / scale;
  scale = next;
  place();
};

// A #keys button's key acting on the shown image.
const act = (key) => {
  const x = frame.clientWidth / 2, y = frame.clientHeight / 2;
  if (key === "+") zoom(1.25, x, y);
  else if (key === "-") zoom(1 / 1.25, x, y);
  else if (key === "f") { scale = 1; dx = 0; dy = 0; place(); }
};

function clearImage() {
  if (!image) return;
  const old = image;
  image = null;
  drag = null;
  old.remove();
  if (zooms) zooms.hidden = true;
}

// A shown image stands in the canvas's place, fitted to the frame; null
// removes it. painted, given with bytes, is called once the image's decode()
// settles, so once it can be painted or has failed to decode. #keys is shown only while it shows, and its buttons act on it
// (listen), never sending a key: "+" scales it by 1.25 and "-" by 1/1.25
// about the frame's centre, and "f" fits it again. The wheel over it scales it by 1.1 per
// 100 CSS pixels of delta about the pointer, and a primary-button drag pans it.
// Its scale stays within 1..32. A CSS transform on the img, which #viewport
// clips, does this; the module is not told.
export function svg(bytes, painted) {
  clearImage();
  if (!bytes) return;
  const next = document.createElement("img");
  next.alt = "SVG image";
  next.onerror = () => {
    if (image === next) fail(new Error("SVG image could not be decoded"));
  };
  image = next;
  scale = 1; dx = 0; dy = 0;
  // A native image drag would take the pointer from the pan.
  next.draggable = false;
  next.style.transformOrigin = "0 0";
  next.style.touchAction = "none";
  place();
  next.addEventListener("wheel", (e) => {
    e.preventDefault();
    const r = frame.getBoundingClientRect();
    // deltaY in CSS pixels, read as viewport.js reads a wheel: a line is the
    // img's line height, else 16 px, and a page is the frame's height.
    const line = parseFloat(getComputedStyle(next).lineHeight) || 16;
    const unit = e.deltaMode === 2 ? r.height : e.deltaMode === 1 ? line : 1;
    zoom(1.1 ** (-e.deltaY * unit / 100), e.clientX - r.left - frame.clientLeft, e.clientY - r.top - frame.clientTop);
  }, { passive: false });
  next.addEventListener("pointerdown", (e) => {
    if (e.button !== 0) return;
    next.setPointerCapture(e.pointerId);
    drag = { id: e.pointerId, x: e.clientX, y: e.clientY };
  });
  next.addEventListener("pointermove", (e) => {
    if (drag?.id !== e.pointerId) return;
    dx += e.clientX - drag.x;
    dy += e.clientY - drag.y;
    drag.x = e.clientX;
    drag.y = e.clientY;
    place();
  });
  // Capture ends with the pointer's release or cancellation.
  next.addEventListener("lostpointercapture", (e) => {
    if (drag?.id === e.pointerId) drag = null;
  });
  // A data: URL, the one image source beyond 'self' that an MCP Apps host's
  // img-src grants (ext-apps 2026-01-26, Security); blob: images are rejected.
  next.src = `data:image/svg+xml;base64,${bytes.toBase64()}`;
  // Before #toolbar and #keys, which then lie over it.
  canvas.after(next);
  if (zooms) zooms.hidden = false;
  next.decode().then(painted, painted);
}

// Enter submits the field's form: its text is sent and the field cleared at
// once, though the turn may wait minutes for an answer. Submission, not a key,
// sends it, since the Enter that ends an input method's composition submits
// nothing. The field stays disabled until the module starts, as an Enter with
// no listener would submit the page. A click on a #keys button acts on the
// shown image (svg). A key pressed in the page goes first to the toolbar's
// shortcuts and help screen (keyed). signal, when given, removes the
// listeners once it aborts.
export function listen(view, signal) {
  for (const button of keys)
    button.addEventListener("click", () => {
      if (image) act(button.dataset.key);
    }, { signal });
  document.addEventListener("keydown", keyed, { capture: true, signal });
  field.form.addEventListener("submit", (e) => {
    e.preventDefault();
    if (field.disabled) return;
    const text = field.value;
    field.value = "";
    view.post({ kind: "typed", text });
  }, { signal });
  document.addEventListener("dragover", (e) => e.preventDefault(), { signal });
  document.addEventListener("drop", (e) => {
    e.preventDefault();
    for (const file of e.dataTransfer.files) view.file(file);
  }, { signal });
}
