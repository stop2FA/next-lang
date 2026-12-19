Deploy: the run-time test mark and the two lints.

Under nl test the runner marks the process, so a test-io that calls Deploy.select is refused production: with
NL_DEPLOY=prod (set for this one command) select is Error (Under-test "prod"); the test prints the error and fails.
The same file carries lint/connect-in-test, which is expected: a test-io that reaches select is the hazard the lint
names, and this file exists to show the run-time half catching it as well.

  $ NL_DEPLOY=prod nl test --format text --seed 42 select-in-test.nl
  select-in-test.nl:9:3 warning lint/connect-in-test: a test-io reaches a real connection; tests run against fakes and pure parts — connect in main
  (Under-test "prod")
  FAIL selects an environment
  1 tests, 1 failed, 0 timed out (seed 42)
  [1]
  $ nl check --format text select-in-test.nl
  select-in-test.nl:9:3 warning lint/connect-in-test: a test-io reaches a real connection; tests run against fakes and pure parts — connect in main
  0 errors, 1 warnings

Under the mark only test is accepted.

  $ NL_DEPLOY=test nl test --format text --seed 42 select-in-test.nl
  select-in-test.nl:9:3 warning lint/connect-in-test: a test-io reaches a real connection; tests run against fakes and pure parts — connect in main
  test
  PASS selects an environment
  1 tests, 0 failed, 0 timed out (seed 42)

A failed selection whose Error arm yields production is lint/deploy-fallback (not suppressible).

  $ nl check --format text fallback.nl
  fallback.nl:7:14 warning lint/deploy-fallback: the fallback for a failed environment selection is production; fail instead
  0 errors, 1 warnings

The clean shape (Error printed, nothing connects) has no diagnostic.

  $ nl check --format text clean.nl
  0 errors, 0 warnings
