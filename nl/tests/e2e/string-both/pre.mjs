// e2e string-both: check.sh runs the melange half as `node --import pre.mjs main.mjs`. The program
// prints with print_endline and touches no DOM; the stub browser (../lib/stub-browser.mjs) is installed only because
// every melange program runs under it.

import { install } from "../lib/stub-browser.mjs";

install();
