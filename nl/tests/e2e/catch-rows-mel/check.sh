#!/usr/bin/env bash
# catch-rows-mel: run.sh passes <nl> <out>. The emitted OCaml holds the one exact Failure arm
# and no wildcard; the JavaScript melange made of it is a try/catch that matches Stdlib.Failure and re-throws anything
# else.
set -u
ml="$2/src/main.ml"
js="$2/_build/default/bin/out/src/main.mjs"
[ -f "$ml" ] && [ -f "$js" ] || { echo "no $ml or $js"; exit 1; }
grep -qF '| exception Stdlib.Failure s -> Error (`Failure s)' "$ml" || { echo "missing the Failure arm in main.ml"; exit 1; }
! grep -qF 'exception _' "$ml" || { echo "a wildcard arm in main.ml"; exit 1; }
# only the match on Stdlib.Failure and a re-throw are pinned, not melange's local names
grep -qF 'MEL_EXN_ID === Stdlib.Failure' "$js" || { echo "missing in main.mjs: MEL_EXN_ID === Stdlib.Failure"; exit 1; }
grep -qE 'throw [A-Za-z_$0-9]+;' "$js" || { echo "missing in main.mjs: a re-throw"; exit 1; }
