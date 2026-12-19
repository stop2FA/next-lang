# Extra check (run.sh: bash check.sh <nl>, from this directory): `nl check` succeeds, prints its
# summary, and the derived code has no total/* diagnostic at all (none suppressed or truncated).
nl=$1
out=$("$nl" check --format json --max-diagnostics 100000 main.nl) || { printf '%s\n' "$out"; echo "nl check failed"; exit 1; }
printf '%s\n' "$out" | grep -q '"summary":' || { printf '%s\n' "$out"; echo "no summary line"; exit 1; }
if printf '%s\n' "$out" | grep -q '"code":"total/'; then
  printf '%s\n' "$out" | grep '"code":"total/'; exit 1
fi
