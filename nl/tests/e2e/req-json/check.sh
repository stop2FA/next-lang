# Extra check (run.sh: bash check.sh <nl>, from this directory): the program uses no counted escape and
# no lint fires: trust.provenance = 0, warnings = 0 (nli_refined = 1, the one refined Decimal.cents).
nl=$1
out=$("$nl" check --format json main.nl) || { printf '%s\n' "$out"; echo "nl check failed"; exit 1; }
printf '%s\n' "$out" | grep -q '"provenance":0' || { printf '%s\n' "$out"; echo "provenance != 0"; exit 1; }
printf '%s\n' "$out" | grep -q '"warnings":0,' || { printf '%s\n' "$out"; echo "warnings != 0"; exit 1; }
printf '%s\n' "$out" | grep -q '"nli_refined":1,' || { printf '%s\n' "$out"; echo "nli_refined != 1"; exit 1; }
