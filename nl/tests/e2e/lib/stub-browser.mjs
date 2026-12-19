// The e2e stub browser, shared by the melange cases' pre.mjs drivers, which run
// with `node --import <case>/pre.mjs main.mjs`. A JS-shaped stub of the browser:
// EventTarget/Node/Element/HTMLElement/Text/Document/FormData classes whose prototypes carry the methods
// Nl_rt_browser_dom.capture reads, a document whose named properties are modelled (a named form becomes
// document[name], a named control becomes form[name]), window/location/history, localStorage, navigator.onLine, a
// scripted fetch that settles only when the driver says, and fake timers over a manual clock (Date.now reads it).
// No real fetch, timer or socket is reachable; Intl is node's own (local ICU data).
//
// install({ clock }) puts the stub on globalThis (clock: the manual clock's start, ms since the epoch; default
// 2026-11-09T00:00:00Z) and returns the driver's handles. waitThen(drive) runs drive from the real setImmediate
// once the program has rendered into #nl-app (main.mjs evaluated); a driver error sets the exit code.

export function install(opts = {}) {
  const log = [];
  const say = (l) => log.push(l);

  // ---- DOM ----

  class EventTarget {
    constructor() { this._ls = new Map(); }
    addEventListener(type, fn) {
      if (!this._ls.has(type)) this._ls.set(type, []);
      const l = this._ls.get(type);
      if (!l.includes(fn)) l.push(fn);
    }
    removeEventListener(type, fn) {
      const l = this._ls.get(type);
      if (l) { const i = l.indexOf(fn); if (i >= 0) l.splice(i, 1); }
    }
    dispatchEvent(ev) {
      if (ev.target === undefined) ev.target = this;
      for (const fn of [...(this._ls.get(ev.type) || [])]) fn(ev);
      return !ev.defaultPrevented;
    }
  }

  class Event {
    constructor(type, init = {}) { this.type = type; this.defaultPrevented = false; Object.assign(this, init); }
    preventDefault() { this.defaultPrevented = true; }
  }

  class Node extends EventTarget {
    constructor() { super(); this._kids = []; this.parentNode = null; }
    get childNodes() { return this._kids; }
    appendChild(c) {
      if (c.parentNode) c.parentNode.removeChild(c);
      this._kids.push(c); c.parentNode = this;
      named(this, c);
      inserted(this, c);
      return c;
    }
    replaceChild(n, old) {
      const i = this._kids.indexOf(old);
      if (i < 0) throw new Error("replaceChild: not a child");
      if (n.parentNode) n.parentNode.removeChild(n);
      this._kids[i] = n; n.parentNode = this; old.parentNode = null;
      named(this, n);
      inserted(this, n);
      return old;
    }
    removeChild(c) {
      const i = this._kids.indexOf(c);
      if (i < 0) throw new Error("removeChild: not a child");
      this._kids.splice(i, 1); c.parentNode = null;
      const s = selectAt(this);
      if (s) s._reset();
      return c;
    }
  }

  class Text extends Node {
    constructor(s) { super(); this.data = s; }
    get textContent() { return this.data; }
    set textContent(s) { this.data = s; }
  }

  class Element extends Node {
    constructor(tag) { super(); this.tagName = tag; this._attrs = []; }
    setAttribute(k, v) {
      const a = this._attrs.find((p) => p[0] === k);
      if (a) a[1] = String(v); else this._attrs.push([k, String(v)]);
    }
    removeAttribute(k) { this._attrs = this._attrs.filter((p) => p[0] !== k); }
    getAttribute(k) { const a = this._attrs.find((p) => p[0] === k); return a ? a[1] : null; }
    get textContent() { return this._kids.map((k) => k.textContent).join(""); }
    set textContent(s) { for (const k of this._kids) k.parentNode = null; this._kids = [new Text(s)]; this._kids[0].parentNode = this; }
    set innerHTML(s) { this._kids = [new Text("[html]" + s)]; }
  }

  class HTMLElement extends Element {
    focus() { say("focus " + this.getAttribute("id")); }
  }

  // The select rule, as Ui_fake_dom has it, after HTML 4.10.7 (select), 4.10.10 (option) and
  // 4.10.21.4 (the entry list): option.selected = true deselects the select's other options, = false resets the
  // select; select.value = v selects the first option of value v, none on no match (selectedIndex -1, value "");
  // inserting a selected option (or an optgroup bringing one, its last) deselects the others; inserting or removing an
  // option resets the select: with none selected, the first non-disabled option is, with several only the last stays; a
  // disabled option may be selected by script; FormData has no entry for a select whose selected option is disabled
  // or which has none.
  class HTMLOptionElement extends HTMLElement {
    constructor(tag) { super(tag); this._selected = false; this._value = null; this.disabled = false; }
    get value() { return this._value ?? this.getAttribute("value") ?? this.textContent; }
    set value(v) { this._value = String(v); }
    get selected() { return this._selected; }
    set selected(b) {
      this._selected = !!b;
      const s = this.parentNode ? selectAt(this.parentNode) : null;
      if (!s) return;
      if (this._selected) for (const o of s.options) { if (o !== this) o._selected = false; }
      else s._reset();
    }
  }

  class HTMLSelectElement extends HTMLElement {
    get options() {
      const os = [];
      for (const k of this._kids) {
        if (k instanceof HTMLOptionElement) os.push(k);
        else if (k instanceof Element && k.tagName === "optgroup") for (const o of k._kids) if (o instanceof HTMLOptionElement) os.push(o);
      }
      return os;
    }
    get selectedIndex() { return this.options.findIndex((o) => o._selected); }
    get value() { const o = this.options.find((o) => o._selected); return o ? o.value : ""; }
    set value(v) {
      let hit = false;
      for (const o of this.options) { o._selected = !hit && o.value === String(v); hit = hit || o._selected; }
    }
    _reset() {
      const os = this.options;
      const sel = os.filter((o) => o._selected);
      if (sel.length > 1) { for (const o of sel.slice(0, -1)) o._selected = false; return; }
      if (sel.length === 1) return;
      const first = os.find((o) => !o.disabled);
      if (first) first._selected = true;
    }
  }

  function selectAt(n) {
    if (n instanceof HTMLSelectElement) return n;
    if (n instanceof Element && n.tagName === "optgroup" && n.parentNode instanceof HTMLSelectElement) return n.parentNode;
    return null;
  }

  function inserted(parent, child) {
    const s = selectAt(parent);
    if (!s) return;
    const brought = child instanceof HTMLOptionElement ? [child]
      : child instanceof Element && child.tagName === "optgroup" ? child._kids.filter((o) => o instanceof HTMLOptionElement) : [];
    const last = brought.filter((o) => o._selected).pop();
    if (last) for (const o of s.options) { if (o !== last) o._selected = false; }
    s._reset();
  }

  // the named-property model: a named control inside a form is form[name]; a named form is document[name]
  function named(parent, child) {
    if (!(child instanceof Element)) return;
    const name = child.getAttribute("name");
    if (name === null) return;
    if (child.tagName === "form") { document[name] = child; say("named document." + name); }
    else if (parent instanceof Element && parent.tagName === "form") { parent[name] = child; say("named form." + name); }
  }

  class Document extends Node {
    createElement(tag) {
      say("create " + tag);
      return tag === "select" ? new HTMLSelectElement(tag) : tag === "option" ? new HTMLOptionElement(tag) : new HTMLElement(tag);
    }
    createTextNode(s) { return new Text(s); }
    getElementById(id) {
      const walk = (n) => {
        if (n instanceof Element && n.getAttribute("id") === id) return n;
        for (const k of n._kids) { const r = walk(k); if (r) return r; }
        return null;
      };
      return walk(this);
    }
    get body() { return this._body; }
    get visibilityState() { return "visible"; }
  }

  class FormData {
    constructor(form) {
      this._e = [];
      const walk = (n) => {
        for (const k of n._kids) {
          const name = k instanceof Element ? k.getAttribute("name") : null;
          if (name !== null && k.tagName === "input") this._e.push([name, k.value ?? ""]);
          else if (name !== null && k instanceof HTMLSelectElement) {
            for (const o of k.options) if (o._selected && !o.disabled) this._e.push([name, o.value]);
            continue;
          }
          walk(k);
        }
      };
      walk(form);
    }
    entries() { return this._e[Symbol.iterator](); }
  }

  const document = new Document();
  const html = new HTMLElement("html");
  document.appendChild(html);
  document._body = new HTMLElement("body");
  html.appendChild(document.body);
  const app = new HTMLElement("div");
  app.setAttribute("id", "nl-app");
  document.body.appendChild(app);

  // ---- window ----

  const window = new EventTarget();
  const location = {
    search: "?who=ann%C3%A9",
    hash: "#/a",
    assign(u) { say("assign " + u); },
  };
  const history = { replaceState(_s, _t, u) { say("replaceState " + u); } };
  const store = new Map([["token", "t0"]]);
  const localStorage = {
    getItem(k) { say("getItem " + k); return store.has(k) ? store.get(k) : null; },
    setItem(k, v) { say("setItem " + k); store.set(k, String(v)); },
    removeItem(k) { say("removeItem " + k); store.delete(k); },
  };
  const navigator = { onLine: true };
  Object.assign(window, { document, location, history, localStorage, navigator });

  // ---- fetch: recorded, settled by the driver ----

  const fetches = [];
  function fetch(url, init) {
    say("fetch " + init.method + " " + url);
    return new Promise((resolve, reject) => {
      const f = { url, init, resolve, reject };
      fetches.push(f);
      init.signal.addEventListener("abort", () => { say("aborted " + url); reject(new DOMException("aborted", "AbortError")); });
    });
  }

  // ---- fake timers over a manual clock ----

  let clock = opts.clock ?? 1794182400000;
  let timerSeq = 0;
  const timers = new Map();
  const setTimeout = (fn, ms) => { const id = ++timerSeq; say("setTimeout " + ms); timers.set(id, { due: clock + ms, fn, every: null }); return id; };
  const setInterval = (fn, ms) => { const id = ++timerSeq; say("setInterval " + ms); timers.set(id, { due: clock + ms, fn, every: ms }); return id; };
  const clearTimeout = (id) => { if (timers.has(id) && timers.get(id).every === null) { say("clearTimeout"); timers.delete(id); } };
  const clearInterval = (id) => { if (timers.has(id) && timers.get(id).every !== null) { say("clearInterval"); timers.delete(id); } };
  function advance(ms) {
    const target = clock + ms;
    for (;;) {
      let best = null;
      for (const [id, t] of timers) if (t.due <= target && (best === null || t.due < best[1].due)) best = [id, t];
      if (best === null) break;
      const [id, t] = best;
      clock = t.due;
      if (t.every === null) timers.delete(id); else t.due += t.every;
      t.fn();
    }
    clock = target;
  }

  Object.assign(globalThis, { EventTarget, Event, Node, Element, HTMLElement, HTMLSelectElement, HTMLOptionElement, Text, Document, FormData, document, window, location, history, localStorage, fetch, setTimeout, setInterval, clearTimeout, clearInterval });
  Object.defineProperty(globalThis, "navigator", { value: navigator, configurable: true, writable: true });
  Date.now = () => clock;
  console.debug = (m) => say(m);

  // ---- the driver's helpers ----

  const realImmediate = globalThis.setImmediate;
  const settle = () => new Promise((r) => realImmediate(r));

  function serialise(n) {
    if (n instanceof Text) return n.data.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
    const attrs = n._attrs.map(([k, v]) => ` ${k}="${v.replace(/&/g, "&amp;").replace(/"/g, "&quot;")}"`).join("");
    return `<${n.tagName}${attrs}>${n._kids.map(serialise).join("")}</${n.tagName}>`;
  }

  const out = (l) => process.stdout.write(l + "\n");
  const byId = (id) => Document.prototype.getElementById.call(document, id);
  const text = (id) => byId(id).textContent;

  // run drive once the program has rendered into #nl-app
  function waitThen(drive) {
    let polls = 0;
    function wait() {
      if (app.childNodes.length > 0) drive().catch((e) => { out("driver error " + e); process.exitCode = 1; });
      else if (++polls > 100000) { out("main.mjs never rendered"); process.exitCode = 1; }
      else realImmediate(wait);
    }
    realImmediate(wait);
  }

  return { app, byId, text, say, out, log, settle, advance, fetches, serialise, waitThen, document, window, location, navigator, Event };
}
