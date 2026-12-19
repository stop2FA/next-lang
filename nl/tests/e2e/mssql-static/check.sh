# Extra check (run.sh: bash check.sh <nl>, from this directory): main.nl checks with no
# diagnostic, and its emitted library links nl_rt.mssql (Mssql.make-config names an Nl_rt_mssql symbol), so the TLS
# stack is built for real. Nothing here connects.
nl=$1
fail() { echo "$1"; exit 1; }
out=$("$nl" check --format json main.nl) || { printf '%s\n' "$out"; fail "nl check failed"; }
printf '%s\n' "$out" | tail -1 | grep -q '"errors":0,"warnings":0' || { printf '%s\n' "$out"; fail "diagnostics in main.nl"; }
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
"$nl" emit --format text --name mssql_static --out "$tmp/p" main.nl > "$tmp/emit.out" 2>&1 || { cat "$tmp/emit.out"; fail "nl emit failed"; }
grep -rqF 'nl_rt.mssql' "$tmp/p" --include=dune || fail "the emitted project does not link nl_rt.mssql"
