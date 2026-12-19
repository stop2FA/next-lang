let map = {};
let base = "file:///";

export function initialize(data) {
  map = data.map;
  base = data.base;
}

export function resolve(specifier, context, nextResolve) {
  if (!specifier.startsWith(".") && !specifier.startsWith("/") && !specifier.includes(":")) {
    for (const key of Object.keys(map)) {
      if (specifier.startsWith(key)) {
        return nextResolve(new URL(map[key] + specifier.slice(key.length), base).href, context);
      }
    }
  }
  return nextResolve(specifier, context);
}
