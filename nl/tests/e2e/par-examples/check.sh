# Extra check (run.sh: bash check.sh <nl>, from this directory): main.nl is examples/par-3.nl; the 07 §13
# examples par-1, 2, 3, 7 check with no diagnostic and pass their tests; par-4, 5, 6 report exactly their
# send error; par-1 builds and prints 14. par-6 is check-only: it imports the
# sqlite3 OCaml library, which nl does not depend on.
nl=$1
ex=../../../../examples
cmp "$ex/par-3.nl" main.nl || { echo "main.nl is not examples/par-3.nl"; exit 1; }
for i in 1 2 3 7; do
  out=$("$nl" check --format json --max-diagnostics 100000 "$ex/par-$i.nl") || { printf '%s\n' "$out"; echo "nl check par-$i failed"; exit 1; }
  if [ "$(printf '%s\n' "$out" | wc -l)" != 1 ] || ! printf '%s\n' "$out" | grep -q '"errors":0,"warnings":0'; then
    printf '%s\n' "$out"; echo "diagnostics on par-$i"; exit 1
  fi
  out=$("$nl" test --seed 1 --format json "$ex/par-$i.nl") || { printf '%s\n' "$out"; echo "nl test par-$i failed"; exit 1; }
  printf '%s\n' "$out" | tail -1 | grep -q '"failed":0' || { printf '%s\n' "$out"; echo "par-$i has failing tests"; exit 1; }
done
for pair in 4:send/unsendable-capture 5:send/lock-escape 6:send/unsendable-capture; do
  i=${pair%%:*}; code=${pair#*:}
  out=$("$nl" check --format json --max-diagnostics 100000 "$ex/par-$i.nl")
  [ "$(printf '%s\n' "$out" | grep -c '"code"')" = 1 ] && printf '%s\n' "$out" | grep -q "\"code\":\"$code\"" && printf '%s\n' "$out" | grep -q '"errors":1,"warnings":0' \
    || { printf '%s\n' "$out"; echo "par-$i is not exactly $code"; exit 1; }
done
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
"$nl" emit --format text --out "$tmp/p1" --name par_1 "$ex/par-1.nl" || { echo "emit par-1 failed"; exit 1; }
dune build --root "$tmp/p1" > "$tmp/build.log" 2>&1 || { cat "$tmp/build.log"; echo "build par-1 failed"; exit 1; }
[ "$("$tmp/p1/_build/default/bin/main.exe")" = 14 ] || { echo "par-1 does not print 14"; exit 1; }
