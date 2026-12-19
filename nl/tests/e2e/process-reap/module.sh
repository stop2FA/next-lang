#!/usr/bin/env bash
# e2e process-reap: the check for a lost SIGCHLD under eio_posix. main.ml is
# built against the nl_rt.eio that findlib resolves (run.sh puts the workspace's install tree first on OCAMLPATH) and
# run 20 times, each a process with no second domain under an external `timeout 30`; any timeout, wrong result or
# non-zero exit fails the case. Without Nl_rt_eio.reap_watch a lost SIGCHLD leaves a run waiting until the timeout,
# so this case fails when reap_watch is missing or does not wake the scheduler.
# Usage: bash module.sh NL WORK   (NL is unused; WORK = scratch directory). Exit 0 iff every run passes.
set -u
work=$2
here=$(cd "$(dirname "$0")" && pwd)
unset INSIDE_DUNE DUNE_ROOT DUNE_BUILD_DIR
mkdir -p "$work/bin"
cp "$here/main.ml" "$work/bin/main.ml"
printf '(lang dune 3.0)\n' > "$work/dune-project"
printf '(executable (name main) (libraries eio eio_posix nl_rt.eio))\n' > "$work/bin/dune"
if ! dune build --root "$work" ./bin/main.exe > "$work/build.log" 2>&1; then echo "FAIL dune build"; cat "$work/build.log"; exit 1; fi
exe="$work/_build/default/bin/main.exe"
rc=0
for i in $(seq 1 20); do
  out=$(timeout 30 "$exe")
  code=$?
  if [ $code -eq 124 ]; then echo "FAIL run $i timed out (a lost SIGCHLD not recovered)"; rc=1
  elif [ $code -ne 0 ] || [ "$out" != "0 of 300 wrong" ]; then echo "FAIL run $i: exit $code, $out"; rc=1; fi
done
exit $rc
