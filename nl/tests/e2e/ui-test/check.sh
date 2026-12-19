# Extra check (run.sh: bash check.sh <nl>, from this directory): main.nl is examples/ui-done-tasks.nl. The three ui
# examples check with no diagnostic (refinement on; the default-on ui lints silent) and pass their Ui.Test tests;
# ui-register's one Html.raw is counted in trust.provenance; ui-bulk-email and ui-register build and print
# expected-bulk-email.txt and expected-register.txt. Every refused fixture of ../../unit/ui gives exactly its code.
nl=$1
ex=../../../../examples
cmp "$ex/ui-done-tasks.nl" main.nl || { echo "main.nl is not examples/ui-done-tasks.nl"; exit 1; }
for f in "$ex"/ui-bulk-email.nl "$ex"/ui-done-tasks.nl "$ex"/ui-register.nl; do
  out=$("$nl" check --format json --max-diagnostics 100000 "$f") || { printf '%s\n' "$out"; echo "nl check $f failed"; exit 1; }
  if [ "$(printf '%s\n' "$out" | wc -l)" != 1 ] || ! printf '%s\n' "$out" | grep -q '"errors":0,"warnings":0'; then
    printf '%s\n' "$out"; echo "diagnostics on $f"; exit 1
  fi
  case $f in
    *ui-register.nl) printf '%s\n' "$out" | grep -q '"provenance":1[,}]' || { printf '%s\n' "$out"; echo "Html.raw not counted in $f"; exit 1; } ;;
    *) printf '%s\n' "$out" | grep -q '"provenance":0[,}]' || { printf '%s\n' "$out"; echo "unexpected provenance count in $f"; exit 1; } ;;
  esac
  out=$("$nl" test --seed 1 --format json "$f") || { printf '%s\n' "$out"; echo "nl test $f failed"; exit 1; }
  printf '%s\n' "$out" | tail -1 | grep -q '"failed":0' || { printf '%s\n' "$out"; echo "$f has failing tests"; exit 1; }
done
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
for n in bulk-email register; do
  lib=ui_$(printf '%s' "$n" | tr -- '-' '_')
  "$nl" emit --format text --out "$tmp/$n" --name "$lib" "$ex/ui-$n.nl" > "$tmp/$n.emit" 2>&1 || { cat "$tmp/$n.emit"; echo "emit ui-$n failed"; exit 1; }
  dune build --root "$tmp/$n" > "$tmp/$n.log" 2>&1 || { cat "$tmp/$n.log"; echo "build ui-$n failed"; exit 1; }
  "$tmp/$n/_build/default/bin/main.exe" > "$tmp/$n.out" || { echo "ui-$n exited non-zero"; exit 1; }
  cmp "$tmp/$n.out" "expected-$n.txt" || { diff "expected-$n.txt" "$tmp/$n.out"; echo "ui-$n output differs"; exit 1; }
done
# the refused fixtures: file, code, how many of it, how many diagnostics in all when more (refused-target: Ui.run is
# emit/target-unsupported and main's Ui.env parameter emit/target-main)
fx=../../unit/ui
want="attr-name ui/attr-name 1
tag-name ui/tag-name 1
wildcard-action lint/ui-wildcard-action 1
unkeyed-response lint/unkeyed-response 1
impure-update lint/ui-impure-update 1
target emit/target-unsupported 1 2
string-href type/mismatch 1
fn-key type/not-comparable 1
test-reused once/reused 1"
[ "$(ls "$fx"/refused-*.nl | wc -l)" = "$(printf '%s\n' "$want" | wc -l)" ] || { ls "$fx"/refused-*.nl; echo "a refused fixture is not listed"; exit 1; }
printf '%s\n' "$want" | while read -r name code n total; do
  f="$fx/refused-$name.nl"
  out=$("$nl" check --no-refine --format json --max-diagnostics 100000 "$f")
  diags=$(printf '%s\n' "$out" | grep -c '^{"schema":1,"code":')
  hits=$(printf '%s\n' "$out" | grep -c "^{\"schema\":1,\"code\":\"$code\"")
  if [ "$diags" != "${total:-$n}" ] || [ "$hits" != "$n" ]; then printf '%s\n' "$out"; echo "refused-$name: want $n $code, got $diags diagnostics ($hits $code)"; exit 1; fi
  if [ "$name" = string-href ] && ! printf '%s\n' "$out" | grep -q '"fixes":\[{[^]]*"title":"a URL comes from'; then printf '%s\n' "$out"; echo "refused-string-href: no URL fix"; exit 1; fi
done || exit 1
