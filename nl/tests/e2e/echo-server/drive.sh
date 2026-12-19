#!/usr/bin/env bash
# Drives the echo server (e2e run.sh passes the built exe as $1): three runs, one connection
# each. Runs 1 and 3 use bash /dev/tcp; run 2 must half-close (send EOF yet keep reading the
# reply), which /dev/tcp cannot do, so it uses perl's core IO::Socket. Every wait and read is
# bounded by `timeout 10`, so a server regression fails the case instead of hanging it.
set -u
exe=$1
port=8099

# opens fd 3 to the server, retrying while it starts (20 x 0.1 s); kills the server on failure
open3() {
  for _ in $(seq 20); do
    if exec 3<>"/dev/tcp/127.0.0.1/$port"; then return 0; fi
    sleep 0.1
  done 2>/dev/null
  echo "could not connect"; kill "$pid" 2>/dev/null; return 1
}

# waits at most 10 s for the server and prints its exit code (124: it did not exit)
finish() {
  for _ in $(seq 100); do kill -0 "$pid" 2>/dev/null || break; sleep 0.1; done
  kill -0 "$pid" 2>/dev/null && { kill "$pid"; wait "$pid"; echo "exit 124 (server hung)"; return; }
  wait "$pid"; echo "exit $?"
}

echo "-- request"
"$exe" & pid=$!
open3 && { printf 'GET /hello HTTP/1.1\r\nHost: x\r\n\r\n' >&3; timeout 10 cat <&3; exec 3<&-; }
echo
finish

echo "-- no blank line"
"$exe" & pid=$!
timeout 10 perl -MIO::Socket::INET -e '
  my $s; for (1..20) { $s = IO::Socket::INET->new(PeerAddr => "127.0.0.1", PeerPort => '"$port"') and last; select(undef, undef, undef, 0.1) }
  $s or die "could not connect\n";
  print $s "GET / HTTP/1.1\r\n"; shutdown($s, 1);
  local $/; my $r = <$s>; print $r // ""' || echo "client failed"
echo
finish

echo "-- closed at once"
"$exe" & pid=$!
open3 && exec 3<&-
echo
finish
