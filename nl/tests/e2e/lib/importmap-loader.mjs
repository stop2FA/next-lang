// Loaded with `node --import`: resolves bare specifiers through the import map named by NL_IMPORTMAP
// (the importmap.json of an `nl build` tree), the way a browser resolves them with the page's import map.
import { register } from "node:module";
import { readFileSync } from "node:fs";
import { pathToFileURL } from "node:url";
import { dirname, resolve } from "node:path";

const file = process.env.NL_IMPORTMAP;
if (file) {
  const parsed = JSON.parse(readFileSync(file, "utf8"));
  const map = parsed.imports ?? parsed;
  const base = pathToFileURL(dirname(resolve(file)) + "/").href;
  register("./importmap-hooks.mjs", import.meta.url, { data: { map, base } });
}
