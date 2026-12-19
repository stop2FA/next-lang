#!/usr/bin/env bash
# Drives examples/routes-todo.nl (main.nl is a byte copy; test_examples.ml pins it) through Web.serve-stdio: the
# requests are written to its stdin through a pipe, never a TCP port, on one keep-alive connection, so the in-memory
# store carries from one request to the next. Its stdout is the responses, CRs dropped and each status line started on a
# line of its own. Nothing connects: the program reaches no Sql, no Deploy and no network. Bounded by `timeout 10`.
set -u
exe=$1
post() { # path content-type body
  printf 'POST %s HTTP/1.1\r\nHost: localhost\r\nContent-Type: %s\r\nContent-Length: %d\r\n\r\n%s' "$1" "$2" "${#3}" "$3"
}
{
  printf 'GET /todos?limit=10 HTTP/1.1\r\nHost: localhost\r\n\r\n'
  post /todos application/json '{"title":"milk"}'
  post /todos/1/done application/json '{}'
  post /todos/1/done application/json '{}'
  post /todos/x/done application/json '{}'
  printf 'GET /nothing HTTP/1.1\r\nHost: localhost\r\n\r\n'
  printf 'DELETE /todos HTTP/1.1\r\nHost: localhost\r\n\r\n'
  post /todos text/plain 'milk'
  printf 'HEAD /todos?limit=10 HTTP/1.1\r\nHost: localhost\r\n\r\n'
  printf 'GET /todos?limit=10 HTTP/1.1\r\nHost: localhost\r\n\r\n'
} | timeout 10 "$exe" --stdio | sed -e 's/\r$//' -e 's/\(.\)HTTP\/1\.1 /\1\nHTTP\/1.1 /g'
code=${PIPESTATUS[1]}
echo
echo "exit $code"
