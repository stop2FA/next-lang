# Extra check (run.sh: bash check.sh <nl>, from this directory): the `nl check` summary reports
# trust.provenance = 1 (the one deliberate Html.raw) and `nl audit --provenance` prints exactly
# one line, of kind "raw".
nl=$1
out=$("$nl" check --format json main.nl) || { printf '%s\n' "$out"; echo "nl check failed"; exit 1; }
printf '%s\n' "$out" | grep -q '"provenance":1' || { printf '%s\n' "$out"; echo "provenance != 1"; exit 1; }
aud=$("$nl" audit --provenance main.nl) || { printf '%s\n' "$aud"; echo "nl audit failed"; exit 1; }
[ "$(printf '%s\n' "$aud" | wc -l)" = 1 ] && printf '%s\n' "$aud" | grep -q '"kind":"raw"' || { printf '%s\n' "$aud"; echo "audit lines"; exit 1; }
