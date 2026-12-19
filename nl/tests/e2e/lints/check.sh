# Extra check (run.sh: bash check.sh <nl>, from this directory): `nl check --format json` reports exactly the
# seven default-on lint codes, once each; `--strict` adds the five --strict ones; trust.lint_allowed = 7 in both.
nl=$1
codes() { grep -o '"code":"lint/[a-z-]*"' | sed 's/"code":"//; s/"$//' | sort | tr '\n' ' '; }
def="lint/catch-discarded-at-init lint/default-on-parse-failure lint/secret-literal lint/shell-argv lint/silent-drop lint/vacuous-guard lint/variant-eq "
strict="lint/epsilon-compare lint/float-eq lint/sentinel-zero lint/unused-field lint/wildcard-sum-arm "
out=$("$nl" check --format json main.nl) || { printf '%s\n' "$out"; echo "nl check failed"; exit 1; }
[ "$(printf '%s\n' "$out" | codes)" = "$def" ] || { printf '%s\n' "$out" | codes; echo "default-on codes"; exit 1; }
printf '%s\n' "$out" | grep -q '"warnings":7,' || { echo "warnings != 7"; exit 1; }
printf '%s\n' "$out" | grep -q '"lint_allowed":7,' || { echo "lint_allowed != 7"; exit 1; }
out=$("$nl" check --strict --format json main.nl) || { printf '%s\n' "$out"; echo "nl check --strict failed"; exit 1; }
want=$(printf '%s\n' $def $strict | sort | tr '\n' ' ')
[ "$(printf '%s\n' "$out" | codes)" = "$want" ] || { printf '%s\n' "$out" | codes; echo "strict codes"; exit 1; }
printf '%s\n' "$out" | grep -q '"warnings":12,' || { echo "strict warnings != 12"; exit 1; }
printf '%s\n' "$out" | grep -q '"lint_allowed":7,' || { echo "strict lint_allowed != 7"; exit 1; }
