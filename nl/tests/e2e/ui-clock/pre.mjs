// e2e ui-clock: loaded with `node --import pre.mjs main.mjs` under the TZ that run.sh pins; the
// stub browser is ../lib/stub-browser.mjs, its manual clock at 2026-05-20T09:59:59Z. The page waits for the clock;
// one second later its every-1000 ms subscription has ticked at 10:00:00Z and the driver prints the DOM.

import { install } from "../lib/stub-browser.mjs";

const { app, out, settle, advance, serialise, waitThen } = install({ clock: 1779271199000 });

async function drive() {
  out("== start");
  out(serialise(app));
  advance(1000);
  await settle();
  out("== ticked");
  out(serialise(app));
}

waitThen(drive);
