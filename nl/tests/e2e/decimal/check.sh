# Extra check (run.sh: bash check.sh <nl>, from this directory): main.nl checks with no diagnostic,
# its trust summary counts the refined Decimal items (nli_refined >= 1), and its three tests pass,
# including parse-micros? "1.5" = Some 1500000.
nl=$1
out=$("$nl" check --format json main.nl) || { printf '%s\n' "$out"; echo "nl check failed"; exit 1; }
printf '%s\n' "$out" | grep -q '"errors":0,"warnings":0' || { printf '%s\n' "$out"; echo "diagnostics"; exit 1; }
printf '%s\n' "$out" | grep -Eq '"nli_refined":[1-9]' || { printf '%s\n' "$out"; echo "no nli_refined"; exit 1; }
out=$("$nl" test --seed 1 --format json main.nl) || { printf '%s\n' "$out"; echo "nl test failed"; exit 1; }
printf '%s\n' "$out" | tail -1 | grep -q '"tests":3,"passed":3,"failed":0' || { printf '%s\n' "$out"; echo "tests"; exit 1; }
