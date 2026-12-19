#!/usr/bin/env bash
# Drives deploy-select (e2e run.sh passes the built exe as $1): eight runs, one without NL_DEPLOY and seven
# with one of five values, each set for that one command only (never exported). Each run prints one line: the
# selected environment's name or the error. The last two set the test marker NL_TEST_CHILD=1 for that one
# command too, as Nl_rt.Test.main does for every process a test starts: the wrapper honours it, so only test is
# accepted.
set -u
exe=$1
env -u NL_DEPLOY "$exe"
NL_DEPLOY=test "$exe"
NL_DEPLOY=dev "$exe"
NL_DEPLOY=staging "$exe"
NL_DEPLOY=prod "$exe"
NL_DEPLOY=nowhere "$exe"
NL_TEST_CHILD=1 NL_DEPLOY=dev "$exe"
NL_TEST_CHILD=1 NL_DEPLOY=test "$exe"
