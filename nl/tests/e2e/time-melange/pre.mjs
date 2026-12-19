// e2e time-melange: loaded with `node --import pre.mjs main.mjs`; the stub browser is
// ../lib/stub-browser.mjs, its manual clock at 2026-11-09T00:00:00Z. One second later the clock subscription has
// ticked once; the driver prints the lines of <pre id="report">, one per text node.

import { install } from "../lib/stub-browser.mjs";

const { byId, out, settle, advance, waitThen } = install({ clock: 1794182400000 });

async function drive() {
  advance(1000);
  await settle();
  for (const n of byId("report").childNodes) out(n.textContent);
}

waitThen(drive);
