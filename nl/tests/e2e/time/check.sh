# Extra check (run.sh: bash check.sh <nl>, from this directory): main.nl checks with no diagnostic (the default-on
# lint/float-time and lint/ambient-clock included) and its tests pass; the pure body (the forms body names below) is
# pure.nl's, byte for byte, and pure.nl names no Eio item; `nl emit --module pure.nl` builds on its own as a library with
# no libraries (Nl_rt.Time inlined), in a scratch dune project this script creates and removes.
nl=$1
out=$("$nl" check --format json main.nl) || { printf '%s\n' "$out"; echo "nl check failed"; exit 1; }
printf '%s\n' "$out" | grep -q '"errors":0,"warnings":0' || { printf '%s\n' "$out"; echo "diagnostics"; exit 1; }
# the count below must track the number of (test ...) forms in main.nl
out=$("$nl" test --seed 1 --format json main.nl) || { printf '%s\n' "$out"; echo "nl test failed"; exit 1; }
printf '%s\n' "$out" | tail -1 | grep -q '"tests":3,"passed":3,"failed":0' || { printf '%s\n' "$out"; echo "tests"; exit 1; }
# The shared part: the top-level forms from `(fn transitions` through `(fn conversions`, compared by text,
# since the files carry no marker lines; body fails when either named form is missing; a form after the
# last named one is not compared
body() { awk -v a="^[(]fn transitions( |$)" -v b="^[(]fn conversions( |$)" '$0 ~ a { on = 1 } on { print } on && $0 ~ b { last = 1 } last && $0 == "" { exit } END { if (!last) exit 1 }' "$1"; }
b1=$(body main.nl) && b2=$(body pure.nl) && [ "$b1" = "$b2" ] || { echo "main.nl's pure body differs from pure.nl"; exit 1; }
! grep -q 'Eio\.' pure.nl || { echo "pure.nl names an Eio item"; exit 1; }
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/into"
cp pure.nl "$tmp/pure.nl"
out=$(cd "$tmp" && "$nl" emit --module pure.nl --into into --format text 2>&1) || { printf '%s\n' "$out"; echo "nl emit --module failed"; exit 1; }
grep -q 'module Nl_rt = struct' "$tmp/into/pure.ml" || { echo "pure.ml does not inline Nl_rt"; exit 1; }
printf '(lang dune 3.0)\n' > "$tmp/into/dune-project"
printf '(library\n (name pure))\n' > "$tmp/into/dune"
out=$(env -u OCAMLPATH dune build --root "$tmp/into" 2>&1) || { printf '%s\n' "$out"; echo "the module does not build on its own"; exit 1; }
