# Extra check (run.sh: bash check.sh <nl>, from this directory): the program of this case is a
# compile-time refine/precondition (exit 1) without --runtime-checks; the case's own build (see
# emit-flags.txt: --no-refine --runtime-checks) turns the same bounds proof into the exit-2 abort.
nl=$1
out=$("$nl" check --format json main.nl); code=$?
[ "$code" = 1 ] || { printf '%s\n' "$out"; echo "nl check: exit $code, expected 1"; exit 1; }
printf '%s\n' "$out" | grep -q '"code":"refine/precondition"' || { printf '%s\n' "$out"; echo "no refine/precondition"; exit 1; }
