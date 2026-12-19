# e2e process-many (run.sh: bash drive.sh <exe>): 1000
# captures of a failing child in one program, two runs under the default Eio backend and eight under
# EIO_BACKEND=posix, each bounded by a timeout. Under eio_posix a SIGCHLD that reaches the main thread just before it
# enters ppoll can be lost, which would leave the child a zombie and capture waiting forever; capture waits under
# Nl_rt_eio.reap_watch, which wakes the scheduler every 0.1 s, so a lost SIGCHLD costs about one period plus
# scheduling delay (not a hard bound) and every run must finish. A run that hangs prints "timed out" instead of the
# line every run must print. A lost signal is rare, so this case seldom detects a missing reap_watch; the detecting
# case is e2e process-reap.
exe=$(realpath "$1")
for b in default default posix posix posix posix posix posix posix posix; do
  if [ "$b" = posix ]; then out=$(EIO_BACKEND=posix timeout 30 "$exe"); else out=$(timeout 30 "$exe"); fi
  [ $? -eq 124 ] && out="timed out"
  echo "$b: $out"
done
