# Extra check (run.sh: bash check.sh <nl>, from this directory): main.nl checks with no diagnostic and trust.provenance 0;
# the example body (the forms body names below) is examples/typestate-pool.nl's, byte for byte; the refused
# companions of nl/tests/unit/once/examples (pool-polymorphic, pool-borrow-escape, pool-reused), each appended
# to main.nl, report exactly once/polymorphic, once/borrow-escape and once/reused.
nl=$1
ex=../../../../examples
companions=../../unit/once/examples
out=$("$nl" check --format json main.nl) || { printf '%s\n' "$out"; echo "nl check failed"; exit 1; }
printf '%s\n' "$out" | grep -q '"errors":0,"warnings":0' || { printf '%s\n' "$out"; echo "diagnostics"; exit 1; }
printf '%s\n' "$out" | grep -q '"provenance":0' || { printf '%s\n' "$out"; echo "provenance != 0"; exit 1; }
# The shared part: the top-level forms from `(fn with-conn` through `(fn run`, compared by text, since the
# files carry no marker lines; body fails when either named form is missing; a form after the last named
# one is not compared
body() { awk -v a="^[(]fn with-conn( |$)" -v b="^[(]fn run( |$)" '$0 ~ a { on = 1 } on { print } on && $0 ~ b { last = 1 } last && $0 == "" { exit } END { if (!last) exit 1 }' "$1"; }
b1=$(body main.nl) && b2=$(body "$ex/typestate-pool.nl") && [ "$b1" = "$b2" ] || { echo "main.nl's body differs from examples/typestate-pool.nl"; exit 1; }
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
for pair in "pool-polymorphic.nl once/polymorphic" "pool-borrow-escape.nl once/borrow-escape" "pool-reused.nl once/reused"; do
  set -- $pair
  cat main.nl "$companions/$1" > "$tmp/$1"
  out=$("$nl" check --format json "$tmp/$1")
  codes=$(printf '%s\n' "$out" | sed -n 's/^{"schema":1,"code":"\([^"]*\)".*/\1/p' | sort | tr '\n' ' ')
  [ "$codes" = "$2 " ] || { printf '%s\n' "$out"; echo "$1: codes [$codes], expected [$2]"; exit 1; }
done
