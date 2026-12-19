// e2e ui-melange: loaded with `node --import pre.mjs main.mjs`. The stub browser is
// ../lib/stub-browser.mjs; this driver runs once the program has rendered, then prints the DOM and the log.

import { install } from "../lib/stub-browser.mjs";

const { app, byId, text, say, out, log, settle, advance, fetches, serialise, waitThen, document, window, location, navigator, Event } = install();

async function drive() {
  out("== start");
  out(serialise(app));
  // 1. a click starts the ticker
  byId("inc").dispatchEvent(new Event("click"));
  // 2. three ticks; the third stops it
  advance(3500);
  // 3. fetch #1 answers: status 200, x-n: 1, a JS string with a 2-byte and a 4-byte character
  fetches[0].resolve({ status: 200, headers: new Headers([["x-n", "1"]]), text: () => Promise.resolve("hé😀") });
  await settle();
  // 4. the hash moves
  location.hash = "#/b";
  window.dispatchEvent(new Event("hashchange"));
  // 5. a form with no on-submit never submits natively
  const form = document.createElement; // the named property: the form itself
  const ev = new Event("submit");
  form.dispatchEvent(ev);
  say("submit prevented " + ev.defaultPrevented);
  // 6a. a second keyed load, rejected by the network
  byId("load2").dispatchEvent(new Event("click"));
  fetches[1].reject(new TypeError("Failed to fetch"));
  await settle();
  say("err " + text("err"));
  // 6b. offline: the load is refused without a fetch
  navigator.onLine = false;
  window.dispatchEvent(new Event("offline"));
  byId("load2").dispatchEvent(new Event("click"));
  await settle();
  say("err " + text("err") + "; " + text("online") + "; fetches " + fetches.length);
  // 6c. back online; key 3 (timeout 500 ms) answers its headers, then its body hangs past the timeout,
  // whose abort fails the body read: a Get that timed out is Refused (Timeout 500), not Lost
  navigator.onLine = true;
  window.dispatchEvent(new Event("online"));
  byId("load3").dispatchEvent(new Event("click"));
  const f3 = fetches[2];
  f3.resolve({
    status: 200,
    headers: new Headers(),
    text: () => new Promise((_, reject) => f3.init.signal.addEventListener("abort", () => reject(new DOMException("aborted", "AbortError")))),
  });
  await settle();
  advance(600);
  await settle();
  say("err " + text("err"));
  out("== end");
  out(serialise(app));
  out("== log");
  for (const l of log) out(l);
}

waitThen(drive);
