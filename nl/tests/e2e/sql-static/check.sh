# Extra check (run.sh: bash check.sh <nl>, from this directory):
# 1. main.nl and the examples sql-hut-booking.nl and sql-hut-rollcall.nl check with no diagnostic, and every
#    single-line query text of examples/sql-*.nl is in main.nl verbatim (the source texts, not the tests' $N forms):
#    n = 4 (sql-hut-booking 3, sql-hut-rollcall 1; sql-status's update is not a select/insert into/with), and so
#    are its copies of the hand-written codecs (tariff-of, offer-of-sql) and of the Rota module; the derived types are
#    not compared; the tool-catalog queries in main.nl (search, by-id, due, shelves) are this case's own;
# 2. each refused fixture nl/tests/unit/sql/refused-*.nl reports exactly one diagnostic, of its own code (two of them
#    warnings), under nl check --no-refine --format json; refused-ro-exec.nl's is type/mismatch with the
#    "read-write connection" hint. Nothing here connects to a database.
nl=$1
repo=$(cd ../../../.. && pwd)
fail() { echo "$1"; exit 1; }
for f in main.nl "$repo"/examples/sql-hut-booking.nl "$repo"/examples/sql-hut-rollcall.nl; do
  out=$("$nl" check --format json "$f") || { printf '%s\n' "$out"; fail "nl check failed: $f"; }
  printf '%s\n' "$out" | tail -1 | grep -q '"errors":0,"warnings":0' || { printf '%s\n' "$out"; fail "diagnostics: $f"; }
done
n=0
while IFS= read -r q; do
  n=$((n + 1))
  grep -qF -- "$q" main.nl || fail "query text of examples/sql-*.nl missing from main.nl: $q"
done < <(ls "$repo"/examples/sql-*.nl | xargs grep -ohE '"(select|insert into|with) [^"]*"' | grep -vF '$')
[ "$n" = 4 ] || fail "expected 4 query texts in examples/sql-*.nl, found $n"
# the hand-written codecs main.nl copies are the examples' own, form for form (a form runs to its first blank line)
form() { awk -v h="$2" 'index($0, h) == 1 { on = 1 } on && $0 == "" { exit } on { print }' "$1"; }
for d in "sql-hut-booking.nl:(fn tariff-of " "sql-hut-booking.nl:(fn offer-of-sql " "sql-hut-rollcall.nl:(module Rota"; do
  f=${d%%:*}; h=${d#*:}
  want=$(form "$repo/examples/$f" "$h"); got=$(form main.nl "$h")
  [ -n "$want" ] && [ "$want" = "$got" ] || fail "main.nl's copy of \`$h\` differs from examples/$f"
done
dir="$repo/nl/tests/unit/sql"
want() {  # file code severity
  out=$("$nl" check --no-refine --format json "$dir/$1")
  diags=$(printf '%s\n' "$out" | grep '"code":')
  [ "$(printf '%s\n' "$diags" | grep -c .)" = 1 ] || { printf '%s\n' "$out"; fail "$1: expected exactly one diagnostic"; }
  printf '%s\n' "$diags" | grep -q "\"code\":\"$2\",\"severity\":\"$3\"" || { printf '%s\n' "$out"; fail "$1: expected $2 ($3)"; }
}
want refused-non-literal.nl sql/non-literal error
want refused-param-missing.nl sql/param-missing error
want refused-param-unreferenced.nl sql/param-unreferenced error
want refused-mode-mismatch.nl sql/mode-mismatch error
want refused-bad-placeholder.nl sql/bad-placeholder error
want refused-params-not-record.nl sql/params-not-record error
want refused-empty-text.nl sql/empty-text error
want refused-like-param.nl lint/sql-like-param warning
want refused-write-reads.nl lint/sql-write-reads warning
want refused-ro-exec.nl type/mismatch error
"$nl" check --no-refine --format json "$dir/refused-ro-exec.nl" | grep '"code":' | grep -q 'read-write connection' || fail "refused-ro-exec.nl: no read-write connection hint"
# every refused file is asserted above: a new one needs its line
[ "$(ls "$dir"/refused-*.nl | wc -l)" = 10 ] || fail "refused-*.nl count changed: add its want line"
