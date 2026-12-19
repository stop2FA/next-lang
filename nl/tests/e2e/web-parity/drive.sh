#!/usr/bin/env bash
# web-parity: main.nl's Web.serve-stdio driven through a pipe, never a TCP port, on one keep-alive
# connection. Run from this directory so the program's cwd holds the checked-in fixture site/. Its stdout is the
# responses, CRs dropped and each status line started on a line of its own.
# Nothing connects: the program reaches no Sql, no Deploy and no network. Bounded by `timeout 10`.
set -u
exe=$1
cd "$(dirname "$0")" || exit 1
get() { # target [extra header lines]
  printf 'GET %s HTTP/1.1\r\nHost: localhost\r\n%s\r\n' "$1" "${2:-}"
}
{
  get '/a/b/?x=1&y' $'via: 1.1 a\r\nVia: 1.0 b\r\n'
  get '/a/b?x=1&y'
  get '//x/'
  get '/partial'
  get '/old/'
  get '/old'
  get '/calm'
  get '/site'
  get '/missing'
  get '/ticks'
} | timeout 10 "$exe" | sed -e 's/\r$//' -e 's/\(.\)HTTP\/1\.1 /\1\nHTTP\/1.1 /g'
code=${PIPESTATUS[1]}
echo
echo "exit $code"
