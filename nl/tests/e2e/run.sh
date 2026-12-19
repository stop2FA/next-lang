#!/usr/bin/env bash
# End-to-end builds: for each tests/e2e/<case>/main.nl, emit a dune project with
# `nl emit --out`, build it OUTSIDE the nl workspace with `dune build --root`, run
# bin/main.exe, and compare its stdout byte-exact with expected.txt. A case may also pin the
# exit code (expected-exit.txt, default 0) and the stderr (expected-stderr.txt). A case with
# drive.sh is run as `bash drive.sh <exe>` instead (servers: it plays the client); its stdout,
# exit code and stderr are what is compared. A case with check.sh also runs
# `bash check.sh <nl> <out>` from its own directory (an extra assertion about the compiler's output,
# e.g. no total/* diagnostic, or about the project built in <out>: routes-client greps its JavaScript); a non-zero exit
# fails the case.
# A case with module.sh (process-reap) is run as `bash module.sh <nl> <work>` and nothing else: the
# script builds and runs the case itself; exit 0 passes (stdout is not compared).
# A case may give extra `nl emit` flags in emit-flags.txt (one line, words split on spaces):
# div-zero-exit2 passes --no-refine, because its subject is the runtime abort of a division the
# refinement checker (rightly) rejects at compile time (06 §6); every other case emits with
# refinement on (the default). runtime-checks passes --no-refine --runtime-checks: its
# program is a compile-time refine/precondition (its check.sh asserts that), and the abort is the subject.
# A case with target.txt = melange (for example ui-melange, time-melange, ui-clock) is emitted with --target
# melange, built with `dune build --root <out> @mel` and run as `TZ=America/Chicago node --import <case>/pre.mjs
# <out>/_build/default/bin/out/bin/main.mjs` (pre.mjs installs the stub browser of lib/stub-browser.mjs and drives the
# program; the TZ pin makes Ui.local-zone? deterministic); its stdout and exit code are compared as for every case.
# A case with build.txt (ui-build; its content is ignored) goes through `nl build --target melange --serve-dir tree` of a
# copy of main.nl in <out>/work instead: its program is run from the single <out>/tree/b-*/bin/main.mjs under
# `node --import pre.mjs --import lib/importmap-loader.mjs` with NL_IMPORTMAP=<out>/tree/importmap.json (the loader
# resolves bare specifiers through the tree's import map, as the page does), and its check.sh is run as
# `bash check.sh <nl> <out>` (--check, stale and modified trees, sha256sum -c). routes-todo drives
# examples/routes-todo.nl's serve-stdio through a pipe (drive.sh); routes-client is its client half under melange.
# catch-rows runs its program from its own directory through drive.sh; catch-rows-mel is a typed row under melange.
# string-both is native; its check.sh emits the same report again under --target melange and runs it
# under node, the output compared with the same expected.txt. regex is a native Regex program. web-parity
# drives Web.serve-stdio through a pipe from its own directory (its fixture site/). https-client
# runs Https.Test.client in process, marked and unmarked, through drive.sh.
# qualified-labels compiles and runs {M.f ..}, {r with M.f ..}, (set! (. r M.f) ..), {M.f} and A.B.f.
# stream-read reads a file, two FIFOs (one written late by drive.sh, one held open and never written) and refused paths through Path.open-in; build-native also builds main.nl with `nl build --native` in its check.sh and runs the printed executable. process-reap is a module.sh case: it builds its main.ml (no .nl) against nl_rt.eio and runs it 20 times, one domain each, under `timeout 30`, the check that fails without Nl_rt_eio.reap_watch. 74 cases.
# A melange case (target.txt) without melc or node on PATH prints `SKIP <case>: <tool> not on PATH` and does not
# count; string-both is native, so it runs, and its check.sh then fails the case: FAIL, not SKIP;
# digest-both likewise. lib/ holds no case.
# Run from anywhere: bash nl/tests/e2e/run.sh. Prints PASS/FAIL <case>; exits 1 if any fails.
set -u

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)   # the nl dune project
nl="$root/_build/default/bin/main.exe"

(cd "$root" && dune build 2>&1 && dune build @install 2>&1) || { echo "FAIL build of nl"; exit 1; }
# the emitted projects find nl_rt in the nl workspace's install tree
export OCAMLPATH="$root/_build/install/default/lib${OCAMLPATH:+:$OCAMLPATH}"
# a dune started from inside another dune (cram, dune test) must not see the outer one
unset INSIDE_DUNE DUNE_ROOT DUNE_BUILD_DIR
# tests never use ambient database settings: each PG* and MSSQL_* name is unset (compgen -e lists names only)
for n in $(compgen -e | grep -E '^(PG|MSSQL_)' || true); do unset "$n"; done

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

failed=0
ran=0
skipped=0
fail() { echo "FAIL $case: $1"; failed=1; }
for dir in "$here"/*/; do
  case=$(basename "$dir")
  out="$work/$case"
  if [ -f "$dir/module.sh" ]; then
    ran=$((ran + 1))
    if bash "$dir/module.sh" "$nl" "$out" > "$work/$case.module" 2>&1; then echo "PASS $case"
    else fail "module.sh"; cat "$work/$case.module"; fi
    continue
  fi
  lib=$(printf '%s' "$case" | tr -- '-' '_')
  # a case is main.nl, emitted with --name <case>; or one other <file>.nl, emitted with the
  # default library name (11 §5), which exercises the unwrapped bin/main.ml entry path
  if [ -f "$dir/main.nl" ]; then src=main.nl; name_opt=(--name "$lib")
  else
    srcs=("$dir"/*.nl)
    [ ${#srcs[@]} = 1 ] && [ -f "${srcs[0]}" ] || continue
    src=$(basename "${srcs[0]}"); name_opt=()
  fi
  # a melange case (target.txt) needs melc and node; without them it is skipped and not counted
  target=ocaml
  [ -f "$dir/target.txt" ] && read -r target < "$dir/target.txt"
  if [ "$target" = melange ]; then
    missing=""
    for t in melc node; do command -v "$t" > /dev/null 2>&1 || { missing=$t; break; }; done
    if [ -n "$missing" ]; then echo "SKIP $case: $missing not on PATH"; skipped=$((skipped + 1)); continue; fi
  fi
  ran=$((ran + 1))
  if [ -f "$dir/build.txt" ]; then
    mkdir -p "$out/work"; cp "$dir/main.nl" "$out/work/main.nl"
    if ! (cd "$out" && "$nl" build --format text --target melange --serve-dir tree "${name_opt[@]}" work/main.nl) > "$work/$case.emit" 2>&1; then
      fail "nl build"; cat "$work/$case.emit"; continue
    fi
    entries=("$out"/tree/b-*/bin/main.mjs)
    if [ ${#entries[@]} != 1 ] || [ ! -f "${entries[0]}" ]; then fail "expected exactly one tree/b-*/bin/main.mjs"; continue; fi
    TZ=America/Chicago NL_IMPORTMAP="$out/tree/importmap.json" node --import "${dir%/}/pre.mjs" --import "$here/lib/importmap-loader.mjs" "${entries[0]}" > "$work/$case.stdout" 2> "$work/$case.stderr"
    code=$?
    ok=1
    if ! cmp -s "$dir/expected.txt" "$work/$case.stdout"; then fail "stdout differs"; diff "$dir/expected.txt" "$work/$case.stdout"; ok=0; fi
    if [ "$code" != 0 ]; then fail "exit $code"; cat "$work/$case.stderr"; ok=0; fi
    if [ -f "$dir/check.sh" ] && ! (cd "$dir" && bash check.sh "$nl" "$out") > "$work/$case.check" 2>&1; then
      fail "check.sh"; cat "$work/$case.check"; ok=0
    fi
    [ $ok = 1 ] && echo "PASS $case"
    continue
  fi
  flags=()
  [ -f "$dir/emit-flags.txt" ] && read -r -a flags < "$dir/emit-flags.txt"
  build_alias=()
  if [ "$target" = melange ]; then flags+=(--target melange); build_alias=(@mel); fi
  # emit from inside the case directory so that file names in messages are the case's own
  if ! (cd "$dir" && "$nl" emit --format text "${flags[@]}" --out "$out" "${name_opt[@]}" "$src") > "$work/$case.emit" 2>&1; then
    fail "nl emit"; cat "$work/$case.emit"; continue
  fi
  if ! dune build --root "$out" "${build_alias[@]}" > "$work/$case.build" 2>&1; then
    fail "dune build"; cat "$work/$case.build"; continue
  fi
  exe="$out/_build/default/bin/main.exe"
  # a melange case runs under node with its pre.mjs (an absolute path) installing the stub browser;
  # a case with drive.sh (a server, say) is run by it: drive.sh <exe>; its stdout is compared
  if [ "$target" = melange ]; then
    TZ=America/Chicago node --import "${dir%/}/pre.mjs" "$out/_build/default/bin/out/bin/main.mjs" > "$work/$case.stdout" 2> "$work/$case.stderr"
  elif [ -f "$dir/drive.sh" ]; then bash "$dir/drive.sh" "$exe" > "$work/$case.stdout" 2> "$work/$case.stderr"
  else "$exe" > "$work/$case.stdout" 2> "$work/$case.stderr"; fi
  code=$?
  want_code=0
  [ -f "$dir/expected-exit.txt" ] && want_code=$(cat "$dir/expected-exit.txt")
  ok=1
  if ! cmp -s "$dir/expected.txt" "$work/$case.stdout"; then
    fail "stdout differs"; diff "$dir/expected.txt" "$work/$case.stdout"; ok=0
  fi
  if [ "$code" != "$want_code" ]; then
    fail "exit $code, expected $want_code"; ok=0
  fi
  if [ -f "$dir/expected-stderr.txt" ] && ! cmp -s "$dir/expected-stderr.txt" "$work/$case.stderr"; then
    fail "stderr differs"; diff "$dir/expected-stderr.txt" "$work/$case.stderr"; ok=0
  fi
  if [ -f "$dir/check.sh" ] && ! (cd "$dir" && bash check.sh "$nl" "$out") > "$work/$case.check" 2>&1; then
    fail "check.sh"; cat "$work/$case.check"; ok=0
  fi
  [ $ok = 1 ] && echo "PASS $case"
done
# every case must run or be skipped: a missing case directory is a failure, not a pass
if [ $((ran + skipped)) -lt 74 ]; then echo "FAIL only $ran of 74 cases ran ($skipped skipped)"; failed=1; fi
exit $failed
