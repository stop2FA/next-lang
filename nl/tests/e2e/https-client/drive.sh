#!/usr/bin/env bash
# https-client: Https.Test.client runs a Web handler in process over a socketpair; nothing
# resolves a name or opens a TCP port. The first run carries the Deploy test mark as a per-command prefix (never
# exported); the second run has no mark, so Https.Test.client aborts: its exit code and stderr line are printed.
# The marked run also routes Https.client-of-net through Https.Test.install (Error before it).
set -u
exe=$1
NL_TEST_CHILD=1 timeout 10 "$exe"
echo "exit $?"
err=$(env -u NL_TEST_CHILD timeout 10 "$exe" 2>&1 > /dev/null)
code=$?
echo "unmarked exit $code"
printf '%s\n' "$err"
