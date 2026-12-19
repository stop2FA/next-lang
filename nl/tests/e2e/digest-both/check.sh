#!/usr/bin/env bash
# digest-both: the melange twin of this case's native run. run.sh passes <nl> <out> and runs this
# from the case directory after the native build and run, whether or not its stdout matched expected.txt. Every
# top-level form of main.nl before `(fn main` is emitted again with --target melange, under a main over Ui.env
# that prints the same lines through io.nli, built with `dune build @mel` and run under node with pre.mjs; its stdout must be
# expected.txt byte for byte, so Digest (md5 is caml_md5 under melange) and Base64 agree across the two targets. Without melc or
# node on PATH this check fails.
set -u
nl="$1"
for t in melc node; do command -v "$t" > /dev/null 2>&1 || { echo "$t not on PATH"; exit 1; }; done
src="$2-mel-src"
out="$2-mel"
mkdir -p "$src"
cp io.nli "$src/io.nli"
{
  echo '(import Io (ocaml "io.nli"))'
  echo
  awk '/^[(]fn main( |$)/ { exit } { print }' main.nl
  echo '(fn main ((env : Ui.env)) : unit'
  echo '  (let ((_ env)) (Io.print (String.concat "\n" (lines ())))))'
} > "$src/main.nl"
grep -q '^(fn lines ' "$src/main.nl" || { echo "no (fn lines in the shared part"; exit 1; }
(cd "$src" && "$nl" emit --format text --target melange --out "$out" --name digest_both main.nl) || { echo "nl emit --target melange failed"; exit 1; }
dune build --root "$out" @mel || { echo "dune build @mel failed"; exit 1; }
node --import "$PWD/pre.mjs" "$out/_build/default/bin/out/bin/main.mjs" > "$out.stdout" || { echo "node exited non-zero"; exit 1; }
diff expected.txt "$out.stdout" || { echo "the melange output differs from expected.txt"; exit 1; }
