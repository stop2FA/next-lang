// e2e ui-select: loaded with `node --import pre.mjs main.mjs`. The stub browser is
// ../lib/stub-browser.mjs; this driver runs once the program has rendered and prints the select's value, its
// selected index and the form's data after each step.

import { install } from "../lib/stub-browser.mjs";

const { app, byId, text, out, settle, serialise, waitThen, Event } = install();

function show(step) {
  const s = byId("status");
  const data = [...new FormData(byId("edit")).entries()].map(([k, v]) => k + "=" + v).join("&");
  out(`== ${step}: value "${s.value}" index ${s.selectedIndex} data "${data}" note "${text("note")}"`);
}

function submit() {
  const ev = new Event("submit");
  byId("edit").dispatchEvent(ev);
  return ev.defaultPrevented;
}

async function drive() {
  show("render");
  out(serialise(app));
  byId("clear").dispatchEvent(new Event("click"));
  await settle();
  show("clear");
  out("submit prevented " + submit());
  await settle();
  show("refused");
  byId("status").value = "closed";
  byId("status").dispatchEvent(new Event("change"));
  await settle();
  show("change");
  submit();
  await settle();
  show("saved");
  out(serialise(app));
}

waitThen(drive);
