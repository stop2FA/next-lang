nl build: the ocaml target is refused, --check verifies a served tree against its stamp, usage errors exit
2. No melc is needed: the tree below is written by hand, with its sum file made by sha256sum and a stamp whose
compiler is not this nl.

The ocaml target has no served tree; nothing is written.

  $ nl build --format text --target ocaml --serve-dir d app.nl
  app.nl:1:1 error build/target-unsupported: `nl build` writes a melange served tree; a native program is `nl build --native FILE --out DIR`
  1 errors, 0 warnings
  [1]
  $ test -e d || echo "no d"
  no d

A directory without a stamp.

  $ nl build --format text --check nowhere
  nowhere/nl-build.json:1:1 error build/no-stamp: `nowhere` has no nl build stamp; it was not written by `nl build --serve-dir nowhere`
  1 errors, 0 warnings
  [1]

Usage errors: --check with a build flag or FILE, FILE without --serve-dir, nothing at all.

  $ nl build --check d --serve-dir e
  nl: build --check DIR takes no FILE and no build flag; the stamp knows its entry
  [2]
  $ nl build --check d --target ocaml
  nl: build --check DIR takes no FILE and no build flag; the stamp knows its entry
  [2]
  $ nl build --check d app.nl
  nl: build --check DIR takes no FILE and no build flag; the stamp knows its entry
  [2]
  $ nl build app.nl
  nl: build FILE needs --serve-dir DIR
  [2]
  $ nl build
  nl: build needs FILE --serve-dir DIR, or --check DIR
  [2]

A tree built by another nl: integrity holds (coreutils agrees), so the compiler is what is reported; the
stamp parsed, or the code would be build/no-stamp.

  $ mkdir -p t/b-00000000/bin
  $ printf 'console.log(1)\n' > t/b-00000000/bin/main.mjs
  $ printf '<!doctype html>\n' > t/index.html
  $ (cd t && find . -type f ! -name nl-build.json ! -name nl-build.sum | sed 's|^\./||' | LC_ALL=C sort | xargs sha256sum > nl-build.sum)
  $ cat t/nl-build.sum
  3879a5d930ae1999b278a3a498f7de3fd83ba8dae59330fcfa2db31c103ac21d  b-00000000/bin/main.mjs
  335fca8574f060eea24ebcdae6b78f32414f5de03da1084fd0e73d710768e3a9  index.html
  $ TD=$(sha256sum t/nl-build.sum | cut -d' ' -f1)
  $ AH=$(sha256sum app.nl | cut -d' ' -f1)

The stamp's source_digest is the sha256 of compiler, flags, tools (k=v, sorted), runtime digest and inputs
(path then observation), NUL-separated; --check recomputes it.

  $ SD=$(printf 'not-this-nl\0dune=d\0melc=m\0ocamlformat=0.28.1\0r\0app.nl{"file":"%s"}' "$AH" | sha256sum | cut -d' ' -f1)
  $ printf '{"compiler":"not-this-nl","entry":"../app.nl","flags":[],"inputs":[["app.nl",{"file":"%s"}]],"nl":"0.0","root":"..","runtime_digest":"r","schema":1,"source_digest":"%s","target":"melange","tools":{"dune":"d","melc":"m","ocamlformat":"0.28.1"},"tree_digest":"%s"}' "$AH" "$SD" "$TD" > t/nl-build.json
  $ (cd t && sha256sum -c nl-build.sum)
  b-00000000/bin/main.mjs: OK
  index.html: OK
  $ nl build --format text --check t
  t/nl-build.json:1:1 error build/compiler-changed: `t` was built by another nl; run `nl build` again
  1 errors, 0 warnings
  [1]

A hand-edited stamp (an input's sha changed to match an edited source) fails its own digest.

  $ cp t/nl-build.json stamp.keep
  $ sed 's/"file":"[0-9a-f]*"/"file":"0000"/' stamp.keep > t/nl-build.json
  $ nl build --format text --check t
  t/nl-build.json:1:1 error build/tree-modified: `t/nl-build.json` differs from its stamp; files in a served tree are written only by `nl build`
  1 errors, 0 warnings
  [1]
  $ cp stamp.keep t/nl-build.json

One file the stamp does not list.

  $ printf 'x' > t/extra.mjs
  $ nl build --format text --check t
  t/nl-build.json:1:1 error build/tree-modified: `t/extra.mjs` differs from its stamp; files in a served tree are written only by `nl build`
  1 errors, 0 warnings
  [1]

`nl test` refuses a stale known tree: a sibling tree whose stamp lists the tested file is checked
before any test; one built by another nl is reported and no test runs. --no-serve-check is the escape hatch.

  $ mkdir g && cd g
  $ printf '(fn double ((n : int)) : int (* n 2))\n\n(test "double of two" (= (double 2) 4))\n' > p.nl
  $ mkdir t && printf '<!doctype html>\n' > t/index.html
  $ (cd t && sha256sum index.html > nl-build.sum)
  $ TD=$(sha256sum t/nl-build.sum | cut -d' ' -f1)
  $ PH=$(sha256sum p.nl | cut -d' ' -f1)
  $ SD=$(printf 'not-this-nl\0dune=d\0melc=m\0ocamlformat=0.28.1\0r\0p.nl{"file":"%s"}' "$PH" | sha256sum | cut -d' ' -f1)
  $ printf '{"compiler":"not-this-nl","entry":"../p.nl","flags":[],"inputs":[["p.nl",{"file":"%s"}]],"nl":"0.0","root":"..","runtime_digest":"r","schema":1,"source_digest":"%s","target":"melange","tools":{"dune":"d","melc":"m","ocamlformat":"0.28.1"},"tree_digest":"%s"}' "$PH" "$SD" "$TD" > t/nl-build.json
  $ nl test --format text --deterministic p.nl
  t/nl-build.json:1:1 error build/compiler-changed: `t` was built by another nl; run `nl build` again
  1 errors, 0 warnings
  [1]
  $ nl test --format text --deterministic --seed 1 --no-serve-check p.nl
  PASS double of two
  1 tests, 0 failed, 0 timed out (seed 1)
