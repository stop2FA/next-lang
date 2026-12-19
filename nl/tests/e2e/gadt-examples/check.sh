# Extra check (run.sh: bash check.sh <nl>, from this directory): main.nl is examples/gadt-interp.nl; the three
# GADT examples check with no diagnostic (refinement on) and pass their tests; gadt-vec and gadt-state build
# and print expected-vec.txt and expected-state.txt.
nl=$1
ex=../../../../examples
cmp "$ex/gadt-interp.nl" main.nl || { echo "main.nl is not examples/gadt-interp.nl"; exit 1; }
for f in "$ex"/gadt-interp.nl "$ex"/gadt-vec.nl "$ex"/gadt-state.nl; do
  out=$("$nl" check --format json --max-diagnostics 100000 "$f") || { printf '%s\n' "$out"; echo "nl check $f failed"; exit 1; }
  if [ "$(printf '%s\n' "$out" | wc -l)" != 1 ] || ! printf '%s\n' "$out" | grep -q '"errors":0,"warnings":0'; then
    printf '%s\n' "$out"; echo "diagnostics on $f"; exit 1
  fi
  out=$("$nl" test --seed 1 --format json "$f") || { printf '%s\n' "$out"; echo "nl test $f failed"; exit 1; }
  printf '%s\n' "$out" | tail -1 | grep -q '"failed":0' || { printf '%s\n' "$out"; echo "$f has failing tests"; exit 1; }
done
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
for n in vec state; do
  "$nl" emit --format text --out "$tmp/$n" --name "gadt_$n" "$ex/gadt-$n.nl" || { echo "emit gadt-$n failed"; exit 1; }
  dune build --root "$tmp/$n" > "$tmp/$n.log" 2>&1 || { cat "$tmp/$n.log"; echo "build gadt-$n failed"; exit 1; }
  "$tmp/$n/_build/default/bin/main.exe" > "$tmp/$n.out" || { echo "gadt-$n exited non-zero"; exit 1; }
  cmp "$tmp/$n.out" "expected-$n.txt" || { echo "gadt-$n output differs"; exit 1; }
done
