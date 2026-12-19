# Extra check (run.sh: bash check.sh <nl>, from this directory): the eight 06 §13 example files
# check with no diagnostic at all, and `nl test` builds them and runs their 33 tests, all passing.
nl=$1
ex=../../../../examples
out=$("$nl" check --format json --max-diagnostics 100000 "$ex"/refine-*.nl) || { printf '%s\n' "$out"; echo "nl check failed"; exit 1; }
if [ "$(printf '%s\n' "$out" | wc -l)" != 1 ] || ! printf '%s\n' "$out" | grep -q '"errors":0,"warnings":0'; then
  printf '%s\n' "$out"; echo "diagnostics on the examples"; exit 1
fi
out=$("$nl" test --seed 1 --format json "$ex"/refine-*.nl) || { printf '%s\n' "$out"; echo "nl test failed"; exit 1; }
printf '%s\n' "$out" | tail -1 | grep -q '"tests":33,"passed":33,"failed":0' || { printf '%s\n' "$out"; echo "not 33/33"; exit 1; }
