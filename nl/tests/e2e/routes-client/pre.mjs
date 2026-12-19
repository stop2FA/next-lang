// e2e routes-client: loaded with `node --import pre.mjs main.mjs`. The stub browser is
// ../lib/stub-browser.mjs (no real fetch). Each fetch the program makes is printed (method, URL, content type, body:
// what Route.fetch built under melange) and answered as examples/routes-todo.nl's server answers it; the status line
// is what Route.settle decoded from the reply.

import { install } from "../lib/stub-browser.mjs";

const { byId, text, out, settle, fetches, waitThen, Event } = install();

function show(i) {
  const f = fetches[i];
  const h = new Headers(f.init.headers || []);
  out(`${f.init.method} ${f.url} | ${h.get("content-type") ?? "-"} | ${f.init.body ?? "-"}`);
}

async function answer(i, status, body) {
  fetches[i].resolve({ status, headers: new Headers([["content-type", "application/json"]]), text: () => Promise.resolve(body) });
  await settle();
  out("status: " + text("status"));
}

async function drive() {
  show(0);
  await answer(0, 200, '["Todos",[]]');
  byId("add").dispatchEvent(new Event("click"));
  show(1);
  await answer(1, 200, '["Created",1]');
  byId("finish").dispatchEvent(new Event("click"));
  show(2);
  await answer(2, 200, '["Done",1]');
  byId("finish").dispatchEvent(new Event("click"));
  await answer(3, 200, '["Stale"]');
  byId("finish").dispatchEvent(new Event("click"));
  await answer(4, 400, '["Route-error","bad-params","id: expected int"]');
  byId("finish").dispatchEvent(new Event("click"));
  await answer(5, 405, '["Route-error","method-not-allowed","method not allowed"]');
  byId("finish").dispatchEvent(new Event("click"));
  await answer(6, 500, '');
  byId("finish").dispatchEvent(new Event("click"));
  await answer(7, 200, '<html>');
}

waitThen(drive);
